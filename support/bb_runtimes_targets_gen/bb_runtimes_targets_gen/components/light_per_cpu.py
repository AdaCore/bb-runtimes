#
# Copyright (C) 2026, AdaCore
#

"""Per-CPU light profile components."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class LightArm(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "qnx":
                self.add_gnat_source("s-traceb__dummy.adb", adacore_subdir=Path("hie"))
            case "vx7r2cert":
                self.add_gnat_source(
                    "s-tracon__zfp-arm.adb", adacore_subdir=Path("hie")
                )


class LightAarch64(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "lynx":
                self.add_gnat_sources(
                    "s-traceb__zfp.adb",
                    "s-tracon__zfp.ads",
                    "s-tracon__zfp-aarch64.adb",
                    adacore_subdir=Path("hie"),
                )
            case "qnx":
                self.add_gnat_sources(
                    "s-traceb__zfp.adb",
                    "s-tracon__zfp.ads",
                    "s-tracon__zfp-aarch64.adb",
                    adacore_subdir=Path("hie"),
                )
            case "vx7r2cert":
                self.add_gnat_source(
                    "s-tracon__zfp-aarch64.adb", adacore_subdir=Path("hie")
                )


class LightPpc(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "vx7r2cert":
                self.add_gnat_source(
                    "s-tracon__zfp-ppc.adb", adacore_subdir=Path("hie")
                )


class LightPpc64(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "vx7r2cert":
                self.add_gnat_source(
                    "s-tracon__zfp-ppc64.adb", adacore_subdir=Path("hie")
                )


class LightX86(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "vx7r2cert":
                self.add_gnat_source(
                    "s-tracon__zfp-x86.adb", adacore_subdir=Path("hie")
                )


class LightX8664(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "vx7r2cert":
                self.add_gnat_source(
                    "s-tracon__zfp-x86_64.adb", adacore_subdir=Path("hie")
                )
