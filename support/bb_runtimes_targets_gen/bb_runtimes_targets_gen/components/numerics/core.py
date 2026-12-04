#
# Copyright (C) 2026, AdaCore
#

"""Ada.Numerics elementary functions core."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class Math(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        self.add_gnat_source("a-nselfu.ads", adacore_subdir=Path("libgnat"))
        self.add_gnat_source("a-numaux__ada.ads", adacore_subdir=Path("hie"))
        match platform:
            case "bb":
                self.add_gnat_sources(
                    "a-ngelfu__ada.ads",
                    "a-ngelfu__ada.adb",
                    "a-nlelfu__ada.ads",
                    "a-nuelfu__ada.ads",
                    "s-gcmain__ada.ads",
                    "s-gcmain__ada.adb",
                    "s-libdou__ada.ads",
                    "s-libdou__ada.adb",
                    "s-libsin__ada.ads",
                    "s-libsin__ada.adb",
                    "s-lidosq__ada.ads",
                    "s-lisisq__ada.ads",
                    "s-libm__ada.ads",
                    "s-libm__ada.adb",
                    "s-libpre__ada.ads",
                    adacore_subdir=Path("hie"),
                )
            case "deos":
                self.add_gnat_sources(
                    "a-ngelfu__cert.ads",
                    "a-ngelfu__cert.adb",
                    "a-nlelfu__cert.ads",
                    "a-nuelfu__cert.ads",
                    "s-gcmain__cert.ads",
                    "s-gcmain__cert.adb",
                    "a-nllefu__cert.ads",
                    "a-nuaufl__light.ads",
                    "a-nalofl__light.ads",
                    "a-nallfl__light.ads",
                    adacore_subdir=Path("hie"),
                )
                self.add_gnat_source(
                    "a-naliop__nolibm.ads", adacore_subdir=Path("libgnat")
                )
            case "freertos":
                self.add_gnat_sources(
                    "a-ngelfu__ada.ads",
                    "a-ngelfu__ada.adb",
                    "a-nlelfu__ada.ads",
                    "a-nuelfu__ada.ads",
                    "s-gcmain__ada.ads",
                    "s-gcmain__ada.adb",
                    "s-libdou__ada.ads",
                    "s-libdou__ada.adb",
                    "s-libsin__ada.ads",
                    "s-libsin__ada.adb",
                    "s-lidosq__ada.ads",
                    "s-lisisq__ada.ads",
                    "s-libm__ada.ads",
                    "s-libm__ada.adb",
                    "s-libpre__ada.ads",
                    adacore_subdir=Path("hie"),
                )
            case "linux":
                self.add_gnat_sources(
                    "a-ngelfu__cert.ads",
                    "a-ngelfu__cert.adb",
                    "a-nlelfu__cert.ads",
                    "a-nuelfu__cert.ads",
                    "s-gcmain__cert.ads",
                    "s-gcmain__cert.adb",
                    "a-nllefu__cert.ads",
                    "a-nuaufl__light-float.ads",
                    "a-nalofl__light.ads",
                    adacore_subdir=Path("hie"),
                )
                self.add_gnat_source("a-naliop.ads", adacore_subdir=Path("libgnat"))
            case "lynx":
                self.add_gnat_sources(
                    "a-ngelfu__cert.ads",
                    "a-ngelfu__cert.adb",
                    "a-nlelfu__cert.ads",
                    "a-nuelfu__cert.ads",
                    "s-gcmain__cert.ads",
                    "s-gcmain__cert.adb",
                    "a-nllefu__cert.ads",
                    "a-nuaufl__light.ads",
                    "a-nalofl__light.ads",
                    "a-nallfl__light.ads",
                    adacore_subdir=Path("hie"),
                )
                self.add_gnat_source("a-naliop.ads", adacore_subdir=Path("libgnat"))
            case "pikeos":
                self.add_gnat_sources(
                    "a-ngelfu__ada.ads",
                    "a-ngelfu__ada.adb",
                    "a-nlelfu__ada.ads",
                    "a-nuelfu__ada.ads",
                    "s-gcmain__ada.ads",
                    "s-gcmain__ada.adb",
                    "s-libdou__ada.ads",
                    "s-libdou__ada.adb",
                    "s-libsin__ada.ads",
                    "s-libsin__ada.adb",
                    "s-lidosq__ada.ads",
                    "s-lisisq__ada.ads",
                    "s-libm__ada.ads",
                    "s-libm__ada.adb",
                    "s-libpre__ada.ads",
                    adacore_subdir=Path("hie"),
                )
            case "qnx":
                self.add_gnat_sources(
                    "a-ngelfu__cert.ads",
                    "a-ngelfu__cert.adb",
                    "a-nlelfu__cert.ads",
                    "a-nuelfu__cert.ads",
                    "s-gcmain__cert.ads",
                    "s-gcmain__cert.adb",
                    "a-nllefu__cert.ads",
                    "a-nuaufl__light.ads",
                    "a-nalofl__light.ads",
                    "a-nallfl__light.ads",
                    adacore_subdir=Path("hie"),
                )
                self.add_gnat_source("a-naliop.ads", adacore_subdir=Path("libgnat"))
            case "vx7r2cert":
                self.add_gnat_sources(
                    "a-ngelfu__cert.ads",
                    "a-ngelfu__cert.adb",
                    "a-nlelfu__cert.ads",
                    "a-nuelfu__cert.ads",
                    "s-gcmain__cert.ads",
                    "s-gcmain__cert.adb",
                    "a-nllefu__cert.ads",
                    "a-nuaufl__light.ads",
                    "a-nalofl__light.ads",
                    "a-nallfl__light.ads",
                    adacore_subdir=Path("hie"),
                )
                self.add_gnat_source(
                    "a-naliop__nolibm.ads", adacore_subdir=Path("libgnat")
                )
