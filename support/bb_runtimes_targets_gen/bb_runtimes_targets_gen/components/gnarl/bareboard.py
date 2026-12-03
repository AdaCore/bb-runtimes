#
# Copyright (C) 2026, AdaCore
#

"""Bareboard GNARL component."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    IncompatibleComponent,
    Profile,
    SourcesAndFlagsComponent,
)

from ..source_policy import allow_missing_without_gnat_checkout


class GnarlBareboard(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        if target.platform != "bb":
            raise IncompatibleComponent()

        # GNAT versions that define Ada_Interrupt_ID in System.Interrupts
        # can supply tasking runtimes without System.Interrupt_Types.
        self.add_gnarl_source(
            "s-inttyp.ads",
            adacore_subdir=Path("hie"),
            allow_missing=allow_missing_without_gnat_checkout,
        )
        self.add_gnarl_source("a-interr.ads", adacore_subdir=Path("libgnarl"))
        self.add_gnarl_sources(
            "a-interr__raven.adb",
            "a-exetim.ads",
            "a-exetim.adb",
            "a-extiin.ads",
            "a-extiin.adb",
            "a-reatim.ads",
            "a-reatim.adb",
            "a-rttiev.ads",
            "a-rttiev.adb",
            "s-bbexti.ads",
            "s-bbexti.adb",
            "s-bbinte.ads",
            "s-bbinte.adb",
            "s-bbprot.ads",
            "s-bbprot.adb",
            "s-bbthqu.ads",
            "s-bbthqu.adb",
            "s-bbthre.ads",
            "s-bbthre.adb",
            "s-bbtiev.ads",
            "s-bbtiev.adb",
            "s-bbtime.ads",
            "s-bcprmu.ads",
            "s-bcprmu.adb",
            "s-interr__raven.ads",
            "s-interr.adb",
            "s-multip.ads",
            "s-multip.adb",
            "s-taprop__bb.adb",
            "s-taprop.ads",
            "s-taspri.ads",
            "s-tpobmu.adb",
            "s-trahoo.ads",
            "s-trahoo.adb",
            "s-osinte.ads",
            adacore_subdir=Path("hie"),
        )
