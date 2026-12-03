#
# Copyright (C) 2026, AdaCore
#

"""Cert profile core components."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class Cert(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        self.add_gnat_sources(
            "a-calclo__deos.adb",
            "a-calend.ads",
            "a-calend.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnat_source("a-elchha.ads", adacore_subdir=Path("libgnat"))
        self.add_gnat_sources(
            "a-elchha__deos.adb",
            "a-except__cert.ads",
            "a-except__cert.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnat_sources(
            "a-exctra.ads",
            "a-exctra.adb",
            "calendar.ads",
            adacore_subdir=Path("libgnat"),
        )
        self.add_gnat_sources(
            "s-except__cert.ads",
            "a-excach__cert.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnat_sources(
            "s-excmac__gcc.adb",
            "s-excmac__gcc.ads",
            adacore_subdir=Path("libgnat"),
        )
        self.add_gnat_sources(
            "s-init.ads",
            "s-parame__cert.adb",
            "s-soflin__cert.ads",
            "s-soflin__cert.adb",
            "s-stalib__raven.ads",
            "s-stalib__raven.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnat_sources(
            "s-traent.ads",
            "s-traent.adb",
            adacore_subdir=Path("libgnat"),
        )
        self.add_gnat_source("s-traceb__cert.ads", adacore_subdir=Path("hie"))
        self.add_gnat_sources(
            "libgcc/unwind-generic.h",
            "libgcc/unwind.inc",
            "libgcc/unwind-pe.h",
            "raise-gcc.c",
            "raise.h",
            "unwind-sjlj-cert.c",
        )

        #  raise-gcc.c needs runtime.h, which CommandLine also installs.
        if not target.has_command_line_arguments:
            self.add_gnat_sources("runtime.h")

        match platform:
            case "deos":
                self.add_gnat_sources(
                    "s-init__deos.adb",
                    "s-parame__deos.ads",
                    "s-traceb__zfp.adb",
                    "s-tracon__zfp.ads",
                    adacore_subdir=Path("hie"),
                )


class CertArm(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-tracon__zfp-arm.adb", adacore_subdir=Path("hie"))
