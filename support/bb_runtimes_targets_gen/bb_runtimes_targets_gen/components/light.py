#
# Copyright (C) 2026, AdaCore
#

"""Light profile family core components."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class Light(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        self.add_gnat_sources(
            "a-chahan__light.ads",
            "a-chahan__light.adb",
            "a-strsup__light.ads",
            "a-strsup__light.adb",
            "a-tags__hie.ads",
            "a-tags__hie.adb",
            "i-c__light.ads",
            "i-c__light.adb",
            "s-assert__xi.adb",
            "s-memory__light.ads",
            adacore_subdir=Path("hie"),
        )
        match platform:
            case "bb":
                self.add_gnat_source("a-elchha__zfp.adb", adacore_subdir=Path("hie"))
            case "freertos":
                self.add_gnat_source("a-elchha__zfp.adb", adacore_subdir=Path("hie"))
            case "linux":
                self.add_gnat_source("a-elchha__zfp.adb", adacore_subdir=Path("hie"))
            case "lynx":
                self.add_gnat_source(
                    "a-elchha__traceback.adb", adacore_subdir=Path("hie")
                )
                self.add_gnat_sources(
                    "s-traent.ads",
                    "s-traent.adb",
                    adacore_subdir=Path("libgnat"),
                )
                self.add_gnat_source("s-traceb__cert.ads", adacore_subdir=Path("hie"))
            case "pikeos":
                self.add_gnat_source("a-elchha__zfp.adb", adacore_subdir=Path("hie"))
            case "qnx":
                self.add_gnat_source(
                    "a-elchha__traceback.adb", adacore_subdir=Path("hie")
                )
                self.add_gnat_sources(
                    "s-traent.ads",
                    "s-traent.adb",
                    adacore_subdir=Path("libgnat"),
                )
                self.add_gnat_source("s-traceb__cert.ads", adacore_subdir=Path("hie"))
            case "vx7r2cert":
                self.add_gnat_source(
                    "a-elchha__traceback.adb", adacore_subdir=Path("hie")
                )
                self.add_gnat_sources(
                    "s-traent.ads",
                    "s-traent.adb",
                    adacore_subdir=Path("libgnat"),
                )
                self.add_gnat_sources(
                    "s-traceb__cert.ads",
                    "s-traceb__zfp.adb",
                    "s-tracon__zfp.ads",
                    adacore_subdir=Path("hie"),
                )


class LightExceptions(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "a-elchha__zfp.ads",
            "a-except__zfp.ads",
            "a-except__zfp.adb",
            adacore_subdir=Path("hie"),
        )


class LightNonTasking(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_sources(
                    "s-sssita.ads",
                    "s-sssita.adb",
                    adacore_subdir=Path("hie"),
                )
            case "deos":
                self.add_gnat_sources(
                    "s-thread__cert.ads",
                    "s-thread__cert.adb",
                    adacore_subdir=Path("hie"),
                )
            case "freertos":
                self.add_gnat_sources(
                    "s-sssita.ads",
                    "s-sssita.adb",
                    adacore_subdir=Path("hie"),
                )
            case "linux":
                self.add_gnat_sources(
                    "s-sssita.ads",
                    "s-sssita.adb",
                    adacore_subdir=Path("hie"),
                )
            case "lynx":
                self.add_gnat_sources(
                    "s-sssita.ads",
                    "s-sssita.adb",
                    adacore_subdir=Path("hie"),
                )
            case "pikeos":
                self.add_gnat_sources(
                    "a-textio__pikeos-light.adb",
                    "s-sssita.ads",
                    "s-sssita.adb",
                    adacore_subdir=Path("hie"),
                )
            case "qnx":
                self.add_gnat_sources(
                    "s-parame__zfp_huge.ads",
                    "s-thread__light.ads",
                    "s-thread__light.adb",
                    adacore_subdir=Path("hie"),
                )
            case "vx7r2cert":
                self.add_gnat_sources(
                    "s-parame__zfp_huge.ads",
                    "s-thread__light.ads",
                    "s-thread__light.adb",
                    adacore_subdir=Path("hie"),
                )


class LightTasking(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        self.add_gnat_sources(
            "s-sssita.ads",
            "s-sssita.adb",
            adacore_subdir=Path("hie"),
        )
        match platform:
            case "linux":
                self.add_gnat_source("s-parame.ads", adacore_subdir=Path("libgnat"))
                self.add_gnat_source("s-init__light.ads", adacore_subdir=Path("hie"))
            case "lynx":
                self.add_gnat_sources(
                    "s-parame.ads",
                    "s-parame.adb",
                    adacore_subdir=Path("libgnat"),
                )
                self.add_gnat_source("s-init__light.ads", adacore_subdir=Path("hie"))
            case "qnx":
                self.add_gnat_sources(
                    "s-parame.ads",
                    "s-parame__qnx.adb",
                    adacore_subdir=Path("libgnat"),
                )
                self.add_gnat_source("s-init__light.ads", adacore_subdir=Path("hie"))
            case "vx7r2cert":
                self.add_gnat_source(
                    "s-parame__vxworks7cert.ads", adacore_subdir=Path("hie")
                )
                self.add_gnat_source(
                    "s-parame__vxworks.adb", adacore_subdir=Path("libgnat")
                )
                self.add_gnat_source("s-init__light.ads", adacore_subdir=Path("hie"))
