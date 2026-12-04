#
# Copyright (C) 2026, AdaCore
#

"""'Image support for decimal fixed-point types."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ImageDecimal(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-imaged.ads",
            "s-imaged.adb",
            "s-imde32.ads",
            adacore_subdir=Path("libgnat"),
        )


class ImageDecimalLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-imde64.ads", adacore_subdir=Path("libgnat"))


class ImageDecimalLLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-imde128.ads", adacore_subdir=Path("libgnat"))
