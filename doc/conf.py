#
# Copyright (C) 2025-2026, AdaCore
#

# Configuration file for the Sphinx documentation builder.

from collections.abc import Callable
from importlib import import_module
from pathlib import Path
import sys
from typing import Any, Protocol, cast

#  Ahead of any installed copy: autodoc must document this checkout, not
#  whatever version the environment happens to have on its path.
repo_root = Path(__file__).resolve().parents[1]
sys.path[:0] = [
    str(repo_root / "support" / "rts_prebuilder_project"),
    str(repo_root / "support" / "bb_runtimes_targets_gen"),
]

# -- Project information -----------------------------------------------------
project = "bb-runtimes"
project_copyright = "2025, AdaCore"
author = "AdaCore"

# -- General configuration ---------------------------------------------------
extensions = [
    "sphinx.ext.autodoc",  # To include docstrings from code
    "sphinx.ext.viewcode",  # To add links to source code
    "sphinx.ext.autosummary",  # To generate summary tables
    "sphinxcontrib.mermaid",  # To support Mermaid diagrams
]

exclude_patterns = ["_build", "Thumbs.db", ".DS_Store"]

# -- Options for HTML output -------------------------------------------------
html_theme = "sphinx_rtd_theme"
html_theme_options = {
    # Keep child pages (the extender reference) visible in the sidebar instead
    # of only when their parent is the current page.
    "collapse_navigation": False,
    "navigation_depth": 3,
}
html_static_path = ["_static"]
html_css_files = ["custom.css"]

# -- Mermaid -----------------------------------------------------------------
# Tracks the newest release on the CDN instead of the version the extension
# happens to pin.
mermaid_version = "latest"

# securityLevel "loose" is what makes the `click` directives in the routing
# diagram work; the default drops them. wrappingWidth caps a label's width, so
# long labels break into lines instead of running out of their box.
mermaid_init_js = """mermaid.initialize({
    startOnLoad: true,
    securityLevel: 'loose',
    flowchart: {useMaxWidth: true, wrappingWidth: 260},
    themeVariables: {fontFamily: 'Lato, Helvetica, Arial, sans-serif'},
});"""

# -- Extension configuration -------------------------------------------------
intersphinx_mapping = {
    "python": ("https://docs.python.org/3", None),
}
# Autosummary settings
autosummary_generate = True

# Signatures show the bare name. The module is already the section heading.
add_module_names = False


class _SphinxApp(Protocol):
    def connect(self, event: str, callback: Callable[..., None], /) -> int: ...


def _documented_target(module_name: str | None, class_name: str | None) -> type | None:
    if module_name != "bb_runtimes_targets_gen.concrete_infrastructure.target":
        return None
    if class_name not in ("Target", "DFBBTarget"):
        return None
    return cast(type, getattr(sys.modules[module_name], class_name))


def _member_owner(target: type, member_name: str) -> type | None:
    return next((base for base in target.__mro__ if member_name in vars(base)), None)


def _base_api_name(base: type) -> str:
    module_name = base.__module__
    if base.__name__ in ("AbstractTarget", "SourcesAndFlagsComponent"):
        module_name = "rts_prebuilder.abstract_infrastructure"
    return f"{module_name}.{base.__qualname__}"


def mark_inherited_target_member(
    app: object,
    what: str,
    name: str,
    obj: object,
    options: object,
    lines: list[str],
) -> None:
    qualified_class, _, member_name = name.rpartition(".")
    module_name, _, class_name = qualified_class.rpartition(".")
    target = _documented_target(module_name, class_name)
    if target is None:
        return

    base = _member_owner(target, member_name)
    if base is not None and base is not target:
        lines[:0] = [
            f":class:`Inherited from {base.__name__} <{_base_api_name(base)}>`.",
            "",
        ]


def group_target_members(
    app: object, domain: str, object_type: str, content: Any
) -> None:
    if domain != "py" or object_type != "class":
        return
    signature = content.parent[0]
    target = _documented_target(signature.get("module"), signature.get("fullname"))
    if target is None:
        return

    nodes = import_module("docutils.nodes")
    addnodes = import_module("sphinx.addnodes")
    groups: dict[type, list[Any]] = {base: [] for base in target.__mro__}
    prefix = f"{target.__name__}."
    for member in list(content):
        if not isinstance(member, addnodes.desc) or member.get("domain") != "py":
            continue
        fullname = member[0].get("fullname", "")
        if not fullname.startswith(prefix):
            continue
        base = _member_owner(target, fullname.removeprefix(prefix))
        if base is not None:
            content.remove(member)
            groups[base].append(member)

    for base, members in groups.items():
        if not members:
            continue
        if base is target:
            heading = nodes.rubric("", f"Defined by {target.__name__}")
        else:
            link = addnodes.pending_xref(
                "",
                nodes.literal("", f"Inherited from {base.__name__}"),
                refdomain="py",
                reftype="class",
                reftarget=_base_api_name(base),
                refexplicit=True,
            )
            heading = nodes.rubric("", "", link)
        content.append(heading)
        content.extend(members)


def setup(app: _SphinxApp) -> None:
    app.connect("autodoc-process-docstring", mark_inherited_target_member)
    app.connect("object-description-transform", group_target_members)
