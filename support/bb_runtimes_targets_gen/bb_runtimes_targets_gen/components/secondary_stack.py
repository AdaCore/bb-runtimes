#
# Copyright (C) 2026, AdaCore
#

"""Secondary stack support variants."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class SecondaryStackSymbol(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-secsta__zfp.ads",
            "s-secsta__zfp.adb",
            adacore_subdir=Path("hie"),
        )


class SecondaryStackSymbolCheri(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-secsta__zfp.ads",
            "s-secsta__cheri.adb",
            adacore_subdir=Path("hie"),
        )


class SecondaryStackSoftlinks(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-secsta__cert.ads",
            "s-secsta__cert.adb",
            adacore_subdir=Path("hie"),
        )
