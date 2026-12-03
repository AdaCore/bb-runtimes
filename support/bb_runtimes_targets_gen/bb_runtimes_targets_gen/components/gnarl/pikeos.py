#
# Copyright (C) 2026, AdaCore
#

"""PikeOS GNARL component."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    IncompatibleComponent,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlPikeos(SourcesAndFlagsComponent):
    """The PikeOS GNARL sources, per PikeOS version.

    PikeOS 4.2 and 5 install the same set: 4.2 is where p4ext appeared, and 5
    kept it.
    """

    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        if target.platform != "pikeos":
            raise IncompatibleComponent()

        self.add_gnarl_source("s-inttyp.ads", adacore_subdir=Path("hie"))
        self.add_gnarl_source("a-interr.ads", adacore_subdir=Path("libgnarl"))
        self.add_gnarl_sources(
            "a-interr__raven.adb",
            "a-reatim.ads",
            "a-reatim.adb",
            "a-textio__pikeos.adb",
            "s-interr__raven.ads",
            "s-multip__raven-default.ads",
            "s-musplo.adb",
            "s-taprop.ads",
            "s-taprop__pikeos.adb",
            "s-taspri__pikeos.ads",
            adacore_subdir=Path("hie"),
        )
        self.add_gnarl_source("s-tpobmu.adb", adacore_subdir=Path("libgnarl"))

        match target.platform_variant:
            case "pikeos3":
                self.add_gnarl_sources(
                    "s-interr__pikeos3.adb",
                    "s-osinte__pikeos3.ads",
                    "s-osinte__pikeos3.adb",
                    adacore_subdir=Path("hie"),
                )
            case "pikeos4":
                self.add_gnarl_sources(
                    "s-interr__pikeos4.adb",
                    "s-osinte__pikeos4.ads",
                    "s-osinte__pikeos4.adb",
                    adacore_subdir=Path("hie"),
                )
            case "pikeos4.2" | "pikeos5":
                self.add_gnarl_sources(
                    "s-interr__pikeos4.adb",
                    "s-osinte__pikeos4.ads",
                    "s-osinte__p4ext.adb",
                    adacore_subdir=Path("hie"),
                )
            case _:
                raise ValueError(f"Unknown PikeOS version: {target.platform_variant}")
