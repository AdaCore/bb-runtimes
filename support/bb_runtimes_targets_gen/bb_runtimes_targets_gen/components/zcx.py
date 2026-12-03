#
# Copyright (C) 2026, AdaCore
#

"""Zero-cost exception propagation support, per unwinder flavor."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class FullZcxArm(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-excmac__arm.adb",
            "s-excmac__arm.ads",
            adacore_subdir=Path("libgnat"),
        )
        self.add_gnat_source("s-traceb__armeabi.adb", adacore_subdir=Path("hie"))


class FullZcxDw2(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-excmac__gcc.ads",
            "s-excmac__gcc.adb",
            adacore_subdir=Path("libgnat"),
        )


class FullZcxDw2Gcc(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        self.add_gnat_sources(
            "libgcc/unwind-dw2-fde.h",
        )
        match platform:
            case "bb":
                self.add_gnat_source("unwind-dw2-fde-bb.c", adacore_subdir=Path("hie"))


class FullZcxAarch64(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-traceb__dwarf.adb", adacore_subdir=Path("hie"))


class FullZcxPpc(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-traceb__ppc.adb", adacore_subdir=Path("hie"))


class FullZcxRiscv(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-traceb__dwarf.adb", adacore_subdir=Path("hie"))


class FullZcxLeon(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-traceb__sparc.adb", adacore_subdir=Path("hie"))


class FullZcxX86(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-traceb__vx653-sim.adb", adacore_subdir=Path("hie"))


class FullZcxX8664(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-traceb__dwarf.adb", adacore_subdir=Path("hie"))
