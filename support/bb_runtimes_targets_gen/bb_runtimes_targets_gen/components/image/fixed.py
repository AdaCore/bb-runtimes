#
# Copyright (C) 2026, AdaCore
#

"""'Image support for ordinary fixed-point types."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ImageFixed(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-imagef.ads",
            "s-imagef.adb",
            "s-imfi32.ads",
            adacore_subdir=Path("libgnat"),
        )


class ImageFixedLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-imfi64.ads", adacore_subdir=Path("libgnat"))


class ImageFixedLLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-imfi128.ads", adacore_subdir=Path("libgnat"))
