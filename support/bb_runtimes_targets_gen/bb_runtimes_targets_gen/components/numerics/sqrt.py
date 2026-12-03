#
# Copyright (C) 2026, AdaCore
#

"""Square-root implementation variants (soft/hard, SP/DP)."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class MathSoftSP(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_source("s-lisisq__ada.adb", adacore_subdir=Path("hie"))
            case "freertos":
                self.add_gnat_source("s-lisisq__ada.adb", adacore_subdir=Path("hie"))
            case "pikeos":
                self.add_gnat_source("s-lisisq__ada.adb", adacore_subdir=Path("hie"))


class MathSoftDP(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_source("s-lidosq__ada.adb", adacore_subdir=Path("hie"))
            case "freertos":
                self.add_gnat_source("s-lidosq__ada.adb", adacore_subdir=Path("hie"))
            case "pikeos":
                self.add_gnat_source("s-lidosq__ada.adb", adacore_subdir=Path("hie"))


class MathHardSP(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_source("s-lisisq__fpu.adb", adacore_subdir=Path("hie"))
            case "freertos":
                self.add_gnat_source("s-lisisq__fpu.adb", adacore_subdir=Path("hie"))
            case "pikeos":
                self.add_gnat_source("s-lisisq__fpu.adb", adacore_subdir=Path("hie"))


class MathHardDP(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_source("s-lidosq__fpu.adb", adacore_subdir=Path("hie"))
            case "freertos":
                self.add_gnat_source("s-lidosq__fpu.adb", adacore_subdir=Path("hie"))
            case "pikeos":
                self.add_gnat_source("s-lidosq__fpu.adb", adacore_subdir=Path("hie"))
