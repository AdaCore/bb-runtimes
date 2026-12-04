#
# Copyright (C) 2026, AdaCore
#

from pathlib import Path

import pytest

from bb_runtimes_targets_gen.components.source_policy import (
    allow_missing_without_gnat_checkout,
)
from bb_runtimes_targets_gen.concrete_infrastructure.engine_interface import (
    engine_interface,
)
from bb_runtimes_targets_gen.targets.arm.cortexar import Zynq7000
from rts_prebuilder.abstract_infrastructure import (
    DefaultSourcePathResolver,
    SourceFile,
    SourceResolutionError,
    TemplateFile,
)
from rts_prebuilder.base_types import UnresolvedPath
from rts_prebuilder.end_user_data import gnat_gcc_dir_selector
from rts_prebuilder.end_user_data.compiler_selector import Compiler, set_compiler
from rts_prebuilder.engine import infrastructure_interface
from rts_prebuilder.engine.file_pair import TemplateFilePair
from rts_prebuilder.engine.profile_specializer import specialize
from rts_prebuilder.engine.runtime_writer import RuntimeWriter


@pytest.fixture
def resolver(monkeypatch):
    # Keep host checkouts out of tests that only configure temporary sources.
    monkeypatch.setattr(gnat_gcc_dir_selector, "_gcc_dir", None)
    monkeypatch.setattr(gnat_gcc_dir_selector, "_gnat_dir", None)
    return DefaultSourcePathResolver()


def test_configured_search_path_order(resolver, tmp_path):
    # Exact path lookup uses the order in which the caller adds directories.
    requested = UnresolvedPath(Path("source.ads"))
    # Reverse lexical order to detect accidental sorting of search paths.
    first = tmp_path / "z"
    second = tmp_path / "a"
    for directory in (first, second):
        directory.mkdir()
        (directory / requested).touch()

    resolver.add_search_paths(first, second)

    # Both files exist at first. Removing the winner exposes the next path.
    assert resolver.resolve(requested) == first / requested
    (first / requested).unlink()
    assert resolver.resolve(requested) == second / requested


def test_path_lookup_accepts_directory_with_variant_like_name(resolver, tmp_path):
    # The resolver treats "__" as part of the name in an exact directory lookup.
    requested = UnresolvedPath(Path("sources__extra"))
    directory = tmp_path / requested
    directory.mkdir()
    resolver.add_search_paths(tmp_path)

    assert resolver.resolve(requested) == directory


def test_default_resolver_order(resolver, tmp_path):
    # For an unhinted source, the GNAT manifest takes precedence. The resolver
    # then tries configured paths, the GCC checkout, and installed runtimes.
    gnat_dir = tmp_path / "gnat-src"
    search_dir = tmp_path / "sources"
    gcc_dir = tmp_path / "gcc-src"
    runtime = tmp_path / "runtime"
    requested = UnresolvedPath(Path("s-memcop.ads"))
    preinstalled_match = runtime / "gnat" / requested
    matches = (
        gnat_dir / requested,
        search_dir / requested,
        gcc_dir / requested,
        preinstalled_match,
    )
    for match in matches:
        match.parent.mkdir(parents=True, exist_ok=True)
        match.touch()

    # Keep this copy throughout the test to catch any implicit library search.
    unqualified_match = gnat_dir / "hie" / requested
    unqualified_match.parent.mkdir()
    unqualified_match.touch()
    (gnat_dir / "MANIFEST.GNAT").write_text(f"{requested}\n")
    (runtime / "ada_source_path").write_text("gnat\n")

    gnat_gcc_dir_selector.set_gnatdir(gnat_dir)
    gnat_gcc_dir_selector.set_gccdir(gcc_dir)
    # Put the runtime first to test that fallback still follows ordinary lookup.
    resolver.add_search_paths(runtime, search_dir)

    # Installed Ada files use their basename without the source variant suffix.
    nested_request = UnresolvedPath(Path("board/s-memcop__variant.ads"))
    assert resolver.resolve(nested_request) == preinstalled_match

    # Each removal reveals the next lookup that can supply this filename.
    for match in matches:
        assert resolver.resolve(requested) == match
        match.unlink()

    with pytest.raises(FileNotFoundError):
        resolver.resolve(requested)


def test_adacore_subdir_selects_checkout_file(resolver, tmp_path):
    # An explicit library hint selects that GNAT library before ordinary lookup.
    gnat_dir = tmp_path / "gnat-src"
    search_dir = tmp_path / "sources"
    requested = UnresolvedPath(Path("s-memcop.ads"))
    root_match = gnat_dir / requested
    checkout_match = gnat_dir / "libgnarl" / requested
    search_match = search_dir / requested
    # The checkout root and a second library hold competing implementations.
    for candidate in (
        root_match,
        gnat_dir / "hie" / requested,
        checkout_match,
        search_match,
    ):
        candidate.parent.mkdir(parents=True, exist_ok=True)
        candidate.touch()
    (gnat_dir / "MANIFEST.GNAT").write_text(f"{requested}\n")

    gnat_gcc_dir_selector.set_gnatdir(gnat_dir)
    resolver.add_search_paths(search_dir)
    source = SourceFile(requested, adacore_subdir=Path("libgnarl"))

    # If the hinted library lacks the file, the resolver tries configured paths.
    assert resolver.resolve(source) == checkout_match
    checkout_match.unlink()
    assert resolver.resolve(source) == search_match

    # A bare request can use the manifest and search paths. The hie copy stays
    # in place through the final miss to catch any implicit checkout lookup.
    assert resolver.resolve(requested) == root_match
    root_match.unlink()
    assert resolver.resolve(requested) == search_match
    search_match.unlink()
    with pytest.raises(FileNotFoundError):
        resolver.resolve(requested)


def test_adacore_subdir_selects_gcc_source(resolver, tmp_path):
    # A checkout hint makes the GCC step look in the specified subdirectory.
    gcc_dir = tmp_path / "gcc-src"
    requested = UnresolvedPath(Path("runtime.c"))
    checkout_match = gcc_dir / "libgcc/config/arm" / requested
    checkout_match.parent.mkdir(parents=True)
    checkout_match.touch()
    gnat_gcc_dir_selector.set_gccdir(gcc_dir)

    source = SourceFile(requested, adacore_subdir=Path("libgcc/config/arm"))
    assert resolver.resolve(source) == checkout_match
    # Without the hint, the GCC lookup only tries the path relative to its root.
    with pytest.raises(FileNotFoundError):
        resolver.resolve(requested)


def test_installed_runtime_root_order(resolver, tmp_path):
    # The resolver searches eligible roots in registration order and reports
    # those roots if none can supply the source.
    requested = UnresolvedPath(Path("s-memcop.ads"))
    unmarked = tmp_path / "unmarked"
    first = tmp_path / "first"
    second = tmp_path / "second"
    matches = (
        first / "nested" / "gnat" / requested,
        second / "adainclude" / requested,
    )
    for candidate in (*matches, unmarked / "gnat" / requested):
        candidate.parent.mkdir(parents=True, exist_ok=True)
        candidate.touch()
    (first / "ada_source_path").touch()
    (second / "ada_source_path").touch()
    (unmarked / "ada_object_path").write_text("adalib\n")
    resolver.add_search_paths(unmarked, first, second)

    # The first eligible runtime wins. Removing its copy exposes the next runtime.
    for candidate in matches:
        assert resolver.resolve(requested) == candidate
        candidate.unlink()

    # The last copy is in an object-only runtime. It lacks the source marker.
    with pytest.raises(FileNotFoundError) as error:
        resolver.resolve(requested)
    assert f"File not found through installed runtimes ({first}, {second})" in str(
        error.value
    )


def test_allow_missing_without_gnat_checkout(monkeypatch, tmp_path):
    monkeypatch.setattr(gnat_gcc_dir_selector, "_gnat_dir", None)
    assert allow_missing_without_gnat_checkout()

    gnat_gcc_dir_selector.set_gnatdir(tmp_path)
    assert not allow_missing_without_gnat_checkout()


@pytest.mark.parametrize("includes_units", [False, True])
def test_standard_tasking_profile_reuses_installed_sources(
    resolver, monkeypatch, tmp_path, includes_units
):
    engine_interface.self_register()
    monkeypatch.setattr(infrastructure_interface, "_resolver", resolver, raising=False)
    set_compiler(Compiler.gnat)
    target = Zynq7000()
    profile = next(p for p in target.profiles if p.base_profile == "light-tasking")
    spec = specialize(target, profile)

    optional_files = (
        "gnat/s-elaall.ads",
        "gnat/s-elaall.adb",
        "gnarl/s-inttyp.ads",
    )
    required_files = ("gnat/ada.ads", "gnarl/a-interr.ads")
    selected_files = {Path(path) for path in (*optional_files, *required_files)}
    spec.sources = [
        source
        for source in spec.sources
        if source.dest_subdir is not None
        and source.dest_path is not None
        and source.dest_subdir / source.dest_path in selected_files
    ]

    runtime = tmp_path / "installed"
    (runtime / "gnat").mkdir(parents=True)
    (runtime / "gnarl").mkdir()
    (runtime / "ada_source_path").write_text("gnat\ngnarl\n")
    for path in required_files:
        (runtime / path).touch()
    if includes_units:
        for path in optional_files:
            (runtime / path).touch()
    resolver.add_search_paths(Path(__file__).resolve().parents[2] / "src", runtime)

    output = tmp_path / "generated"
    RuntimeWriter(spec).install(output, link=False, overwrite=False)
    for path in required_files:
        assert (output / path).is_file()
    for path in optional_files:
        assert (output / path).is_file() == includes_units

    (runtime / "gnarl/a-interr.ads").unlink()
    with pytest.raises(SourceResolutionError, match=r"resolve path: a-interr\.ads"):
        RuntimeWriter(spec)

    if not includes_units:
        (runtime / "gnarl/a-interr.ads").touch()
        gnat_dir = tmp_path / "gnat-src"
        gnat_dir.mkdir()
        (gnat_dir / "MANIFEST.GNAT").write_text("ada.ads\n")
        gnat_gcc_dir_selector.set_gnatdir(gnat_dir)
        with pytest.raises(SourceResolutionError, match="Could not resolve 3 sources"):
            RuntimeWriter(spec)


@pytest.mark.parametrize(
    ("template", "installed_path", "rendered_content"),
    [
        (
            "shared/s-bbpara__cortexm0p.ads.tmpl",
            "gnarl/s-bbpara.ads",
            "package System.BB.Parameters is\n"
            "   Max_Number_Of_CPUs : constant := 1;\n"
            "end System.BB.Parameters;\n",
        ),
        (
            "arm/rpi/rp2040/start-rom.S.tmpl",
            "gnat/start-rom.S",
            ".equ Max_Number_Of_CPUs, 1\n",
        ),
    ],
)
def test_installed_runtime_reuses_rendered_template(
    resolver, monkeypatch, tmp_path, template, installed_path, rendered_content
):
    # The resolver prefers the checkout source and falls back to the installed runtime.
    requested = UnresolvedPath(Path(template))
    checkout = tmp_path / "checkout"
    checkout_template = checkout / requested
    checkout_rendered = checkout_template.with_name(Path(installed_path).name)
    checkout_rendered.parent.mkdir(parents=True)
    checkout_rendered.write_text(rendered_content)
    resolver.add_search_paths(checkout)

    # The ordinary search requires an exact filename match.
    with pytest.raises(FileNotFoundError):
        resolver.resolve(requested)

    runtime = tmp_path / "runtime"
    installed = runtime / installed_path
    installed.parent.mkdir(parents=True)
    installed.write_text(rendered_content)
    (runtime / "ada_source_path").write_text(f"{installed.parent.name}\n")
    resolver.add_search_paths(runtime)

    checkout_template.touch()
    assert resolver.resolve(requested) == checkout_template
    checkout_template.unlink()
    assert resolver.resolve(requested) == installed

    # The new configuration requests two CPUs. The installed source keeps one.
    monkeypatch.setattr(infrastructure_interface, "_resolver", resolver, raising=False)
    source = TemplateFile(requested, dest_subdir=Path(installed_path).parent)
    output = tmp_path / "output"
    TemplateFilePair(source, {"Max_Number_Of_CPUs": "2"}).install(output, link=False)
    assert (output / installed_path).read_text() == rendered_content


def test_installed_runtime_rejects_duplicate_sources(resolver, tmp_path):
    # Two matches within one runtime are ambiguous. The error must name both files.
    requested = UnresolvedPath(Path("s-memcop.ads"))
    runtime = tmp_path / "runtime"
    first = runtime / "gnat" / requested
    second = runtime / "gnat_user" / requested
    for candidate in (first, second):
        candidate.parent.mkdir(parents=True)
        candidate.touch()
    (runtime / "ada_source_path").touch()
    resolver.runtime_installation_resolver.add_search_paths(runtime)

    with pytest.raises(ValueError, match="Ambiguous source") as error:
        resolver.resolve(requested)

    assert str(first) in str(error.value)
    assert str(second) in str(error.value)
