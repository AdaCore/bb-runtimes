#
# Copyright (C) 2026, AdaCore
#

"""'Image support for integer types."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ImageInt(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-imagew.ads",
            "s-imagew.adb",
            "s-imgwiu.ads",
            adacore_subdir=Path("libgnat"),
        )


class ImageIntLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-imgllw.ads", adacore_subdir=Path("libgnat"))


class ImageIntLLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-imglllw.ads", adacore_subdir=Path("libgnat"))
