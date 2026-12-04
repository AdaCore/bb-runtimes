#
# Copyright (C) 2025-2026, AdaCore
#

from pathlib import Path
from typing import override

from rts_prebuilder.end_user_data.gnat_gcc_dir_selector import get_gccdir, get_gnatdir

from ..helpers.read_manifest import read_manifest
from ..source_file import SourceFile
from . import AbstractResolutionStep, OutcomeDescription


class GnatDirManifestResolutionStep(AbstractResolutionStep):
    """Resolve manifest-listed root files in GNAT source checkouts for internal
    AdaCore codebases.
    """

    @override
    def resolver_func(
        self, source: SourceFile
    ) -> tuple[Path | None, OutcomeDescription]:
        """Look up a manifest entry in the GNAT checkout root.

        :param source: Declaration with a bare filename and no checkout hint.
        """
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
        """Look up a source under the specified GNAT checkout subdirectory.

        :param source: Declaration whose checkout hint selects the search directory.
        """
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
        """Look up a source in the configured GCC checkout.

        :param source: Declaration with a path relative to the checkout or its hinted subdirectory.
        """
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
