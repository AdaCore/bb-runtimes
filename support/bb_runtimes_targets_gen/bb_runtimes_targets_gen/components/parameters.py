#
# Copyright (C) 2026, AdaCore
#

"""System.Parameters variants (memory profile sizing)."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ParametersSmall(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_sources(
                    "s-parame__small.ads",
                    "s-parame.adb",
                    adacore_subdir=Path("hie"),
                )


class ParametersLarge(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_sources(
                    "s-parame__large.ads",
                    "s-parame.adb",
                    adacore_subdir=Path("hie"),
                )


class ParametersHuge(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_sources(
                    "s-parame__huge.ads",
                    "s-parame.adb",
                    adacore_subdir=Path("hie"),
                )


class ParametersLightSmall(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_source(
                    "s-parame__zfp_small.ads", adacore_subdir=Path("hie")
                )
            case "freertos":
                self.add_gnat_source(
                    "s-parame__zfp_small.ads", adacore_subdir=Path("hie")
                )
            case "linux":
                self.add_gnat_source(
                    "s-parame__zfp_small.ads", adacore_subdir=Path("hie")
                )
            case "lynx":
                self.add_gnat_source(
                    "s-parame__zfp_small.ads", adacore_subdir=Path("hie")
                )


class ParametersLightLarge(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_source("s-parame__zfp.ads", adacore_subdir=Path("hie"))
            case "freertos":
                self.add_gnat_source("s-parame__zfp.ads", adacore_subdir=Path("hie"))
            case "linux":
                self.add_gnat_source("s-parame__zfp.ads", adacore_subdir=Path("hie"))
            case "lynx":
                self.add_gnat_source("s-parame__zfp.ads", adacore_subdir=Path("hie"))


class ParametersLightHuge(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_source(
                    "s-parame__zfp_huge.ads", adacore_subdir=Path("hie")
                )
            case "freertos":
                self.add_gnat_source(
                    "s-parame__zfp_huge.ads", adacore_subdir=Path("hie")
                )
            case "linux":
                self.add_gnat_source(
                    "s-parame__zfp_huge.ads", adacore_subdir=Path("hie")
                )
            case "lynx":
                self.add_gnat_source(
                    "s-parame__zfp_huge.ads", adacore_subdir=Path("hie")
                )
