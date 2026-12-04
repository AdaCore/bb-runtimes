#
# Copyright (C) 2026, AdaCore
#

"""Long Long Float bindings for the math library."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class MathLongLong64bit(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_source("a-nllefu.ads", adacore_subdir=Path("libgnat"))
            case "freertos":
                self.add_gnat_source("a-nllefu.ads", adacore_subdir=Path("libgnat"))
            case "linux":
                self.add_gnat_source("a-nallfl__light.ads", adacore_subdir=Path("hie"))
            case "pikeos":
                self.add_gnat_source("a-nllefu.ads", adacore_subdir=Path("libgnat"))


class MathLongLong80bit(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnat_sources(
                    "s-lilodo__ada.ads",
                    "s-lilodo__ada.adb",
                    "s-lldosq__ada.ads",
                    "s-lldosq__fpu.adb",
                    "a-nllefu__ada.ads",
                    adacore_subdir=Path("hie"),
                )
            case "linux":
                self.add_gnat_sources(
                    "a-nallfl__light-long-double.ads",
                    adacore_subdir=Path("hie"),
                )
            case "pikeos":
                self.add_gnat_sources(
                    "s-lilodo__ada.ads",
                    "s-lilodo__ada.adb",
                    "s-lldosq__ada.ads",
                    "s-lldosq__fpu.adb",
                    "a-nllefu__ada.ads",
                    adacore_subdir=Path("hie"),
                )
