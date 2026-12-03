#
# Copyright (C) 2025-2026, AdaCore
#

from abc import ABC, abstractmethod
from glob import escape
from pathlib import Path
from typing import override

from rts_prebuilder.end_user_data.logger import get_logger

from ..source_file import SourceFile, TemplateFile, dest_name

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
        """Return the matching path or ``None``, with a description of the outcome.

        :param source: Source declaration with the path and any checkout hint.
        """
        ...

    def __call__(self, source: SourceFile) -> tuple[Path | None, OutcomeDescription]:
        """Resolve the source declaration with this step.

        :param source: Source declaration passed to ``resolver_func()``.
        """
        return self.resolver_func(source)


class SearchPathsResolutionStep(AbstractResolutionStep):
    """Search for the exact path in the order the directories were configured."""

    def __init__(self) -> None:
        self._search_paths: list[Path] = []

    def add_search_paths(self, *paths: Path) -> None:
        """Append search directories in the given order.

        :param paths: Directories for exact relative path lookup.
        """
        for path in paths:
            self._search_paths.append(path)

    @override
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        """Resolve the source in the configured search paths.

        :param source: Declaration whose unresolved path is relative to each search directory.
        """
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


class RuntimeInstallationResolutionStep(AbstractResolutionStep):
    """Supply missing sources from a compatible, previously installed GNAT runtime.

    The caller must pass compatible runtimes because this step matches
    sources by basename. Installed Ada sources use their final names, so a
    request for ``s-secsta__zfp.adb`` searches for ``s-secsta.adb``.
    Installed runtimes contain rendered files, so for ``start-rom.S.tmpl``
    this step searches for ``start-rom.S``.
    """

    def __init__(self) -> None:
        self._search_paths: list[Path] = []

    def add_search_paths(self, *paths: Path) -> None:
        """Register roots that contain an ``ada_source_path`` file, in order.

        :param paths: Candidate runtime roots to check at registration time.
        """
        self._search_paths.extend(
            root for root in paths if (root / "ada_source_path").is_file()
        )

    @override
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        """Search each registered runtime root recursively for a matching file.

        Return the match from the first root that supplies one.
        Raise ``ValueError`` if that root contains multiple matches.

        :param source: Declaration whose relative path supplies the basename to search for.
        """
        unresolved_src_path = source.unresolved_src_path
        if unresolved_src_path.is_absolute() or not unresolved_src_path.name:
            return None, "Not a relative source filename"

        filename = unresolved_src_path.name
        if isinstance(source, TemplateFile) or unresolved_src_path.suffix in (
            ".ads",
            ".adb",
        ):
            filename = dest_name(unresolved_src_path).name

        pattern = escape(filename)
        for root in self._search_paths:
            matches = [path for path in root.rglob(pattern) if path.is_file()]
            if len(matches) > 1:
                paths = "\n".join(f"  - {path}" for path in sorted(matches))
                raise ValueError(
                    f"Ambiguous source {unresolved_src_path} in installed runtime "
                    f"{root}:\n{paths}"
                )
            if matches:
                return matches[0], f"Source found in installed runtime {root}"

        listed = (
            ", ".join(str(root) for root in self._search_paths) or "none configured"
        )
        return None, f"File not found through installed runtimes ({listed})"
