#
# Copyright (C) 2025-2026, AdaCore
#

from abc import ABC, abstractmethod
from glob import escape
from pathlib import Path
from typing import override

from rts_prebuilder.end_user_data.gnat_gcc_dir_selector import get_gccdir, get_gnatdir
from rts_prebuilder.end_user_data.logger import get_logger

from .helpers.read_manifest import read_manifest
from .source_file import SourceFile, dest_name

log = get_logger(__name__)

type OutcomeDescription = str
"""
String describing the resolution method used.
"""


class AbstractResolutionStep(ABC):
    """Resolve a source declaration."""

    @abstractmethod
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        """Return the matching path or ``None``, with a description of the outcome."""
        ...

    def __call__(self, source: SourceFile) -> tuple[Path | None, OutcomeDescription]:
        """Resolve the source declaration with this step."""
        return self.resolver_func(source)


class SearchPathsResolutionStep(AbstractResolutionStep):
    """Search for the exact path in the order the directories were configured."""

    def __init__(self) -> None:
        self._search_paths: list[Path] = []

    def add_search_paths(self, *paths: Path) -> None:
        """
        Add a search path to the resolver.

        TODO: Consider adding a parameter to specify position in the list
              for more control.

        :param paths: The path to add to the search paths. (Order is preserved)
        """
        for path in paths:
            self._search_paths.append(path)

    @override
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        """Resolve the source in the configured search paths."""
        for d in self._search_paths:
            candidate = d / source.unresolved_src_path
            if candidate.exists():
                return candidate, "File was found in search paths"

        # Flag any configured search path that does not exist on disk: a likely
        # cause for the file not being found.
        tried = [
            f"{d}{' (WARNING: does not exist)' if not d.exists() else ''}"
            for d in self._search_paths
        ]
        listed = ", ".join(tried) if tried else "none configured"
        return None, f"File not found in search paths ({listed})"


class GnatDirManifestResolutionStep(AbstractResolutionStep):
    """Resolve manifest-listed root files in GNAT source checkouts for internal
    AdaCore codebases.
    """

    @override
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        if source.adacore_subdir is not None:
            return None, "Source specifies an AdaCore checkout subdirectory"

        unresolved_src_path = source.unresolved_src_path
        gnatdir = get_gnatdir()
        manifest = read_manifest(gnatdir)

        # Only handle single filenames (no path components)
        if len(unresolved_src_path.parts) != 1 or not gnatdir:
            return None, "Not a manifest file (has path components or no GNAT dir)"

        # Construct and verify the path
        resolved_path = gnatdir / unresolved_src_path

        if resolved_path.exists():
            # Check if file is in manifest
            if unresolved_src_path.name not in manifest:
                raise Exception(
                    f"Error: source file {unresolved_src_path} found in GNAT dir"
                    " but not listed in MANIFEST"
                )

            return (
                resolved_path,
                f"File was found in GNAT {gnatdir} dir root (from manifest)",
            )
        else:
            return None, "File not in GNAT dir"


class GnatDirLibsResolutionStep(AbstractResolutionStep):
    """Resolve a source in the GNAT checkout subdirectory given by ``adacore_subdir``."""

    @override
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        adacore_subdir = source.adacore_subdir
        if adacore_subdir is None:
            return None, "Source has no AdaCore checkout subdirectory hint"

        unresolved_src_path = source.unresolved_src_path
        gnatdir = get_gnatdir()
        if not gnatdir or not unresolved_src_path.parts:
            return None, "No GNAT dir configured or empty path"

        candidate = gnatdir / adacore_subdir / unresolved_src_path
        if candidate.is_file():
            return (
                candidate,
                f"Source found in GNAT checkout subdirectory {adacore_subdir}",
            )
        return None, f"Source not found in GNAT checkout subdirectory {adacore_subdir}"


class GccDirResolutionStep(AbstractResolutionStep):
    """Resolve sources in the internal GCC checkout."""

    @override
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        gccdir = get_gccdir()

        if not gccdir:
            return None, "No GCC dir configured"

        # Construct and verify the path
        resolved_path = (
            gccdir / (source.adacore_subdir or Path()) / source.unresolved_src_path
        )
        if resolved_path.exists():
            return resolved_path, "File was found in the GCC checkout"
        else:
            return None, "File not found in GCC dir"


class RuntimeInstallationResolutionStep(AbstractResolutionStep):
    """Supply missing sources from a compatible, previously installed runtime.

    Search each configured root with an ``ada_source_path`` file recursively
    and in registration order. Installed Ada sources use their final names,
    so a request for ``s-secsta__zfp.adb`` searches for ``s-secsta.adb``.
    Raise ``ValueError`` if a root contains more than one matching file.
    """

    def __init__(self) -> None:
        self._search_paths: list[Path] = []

    def add_search_paths(self, *paths: Path) -> None:
        """Register candidate runtime roots in search order."""
        self._search_paths.extend(paths)

    @override
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        unresolved_src_path = source.unresolved_src_path
        if unresolved_src_path.is_absolute() or not unresolved_src_path.name:
            return None, "Not a relative source filename"

        filename = unresolved_src_path.name
        if unresolved_src_path.suffix in (".ads", ".adb"):
            filename = dest_name(unresolved_src_path).name

        pattern = escape(filename)
        for root in self._search_paths:
            if not (root / "ada_source_path").is_file():
                continue

            matches = [path for path in root.rglob(pattern) if path.is_file()]
            if len(matches) > 1:
                paths = "\n".join(f"  - {path}" for path in sorted(matches))
                raise ValueError(
                    f"Ambiguous source {unresolved_src_path} in installed runtime "
                    f"{root}:\n{paths}"
                )
            if matches:
                candidate = matches[0]
                if filename != unresolved_src_path.name:
                    log.warning(
                        f"No match for {unresolved_src_path}. Using {candidate}."
                    )
                return candidate, f"Source found in installed runtime {root}"

        return None, "File not found through installed runtimes."
