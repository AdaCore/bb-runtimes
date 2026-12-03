#
# Copyright (C) 2026, AdaCore
#

"""'Image support for character types."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ImageChar(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-imgcha.adb",
            "s-imgcha.ads",
            adacore_subdir=Path("libgnat"),
        )


class ImageWideChar(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-imgwch.ads",
            "s-imgwch.adb",
            adacore_subdir=Path("libgnat"),
        )
