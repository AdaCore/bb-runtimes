#
# Copyright (C) 2026, AdaCore
#

"""Per-CPU GNARL components."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlAarch64(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "linux":
                self.add_gnarl_source(
                    "s-oscons__linux-aarch64.ads", adacore_subdir=Path("hie")
                )
                self.add_gnarl_sources(
                    "s-parame__aarch64-linux.adb",
                    adacore_subdir=Path("libgnat"),
                )
            case "qnx":
                self.add_gnarl_source(
                    "s-oscons__qnx-aarch64.ads", adacore_subdir=Path("hie")
                )
            case "vx7r2cert":
                self.add_gnarl_source(
                    "s-vxwork__aarch64.ads", adacore_subdir=Path("libgnarl")
                )


class GnarlArm(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "vx7r2cert":
                self.add_gnarl_source(
                    "s-vxwork__arm.ads", adacore_subdir=Path("libgnarl")
                )


class GnarlPpc(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "vx7r2cert":
                self.add_gnarl_source(
                    "s-vxwork__ppc.ads", adacore_subdir=Path("libgnarl")
                )


class GnarlX86(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "linux":
                self.add_gnarl_source(
                    "s-oscons__linux-x86.ads", adacore_subdir=Path("hie")
                )
                self.add_gnarl_source("s-parame.adb", adacore_subdir=Path("libgnat"))
            case "vx7r2cert":
                self.add_gnarl_source(
                    "s-vxwork__x86.ads", adacore_subdir=Path("libgnarl")
                )


class GnarlX8664(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "linux":
                self.add_gnarl_source(
                    "s-oscons__linux-x86_64.ads", adacore_subdir=Path("hie")
                )
                self.add_gnarl_source("s-parame.adb", adacore_subdir=Path("libgnat"))
            case "vx7r2cert":
                self.add_gnarl_source(
                    "s-vxwork__x86.ads", adacore_subdir=Path("libgnarl")
                )
