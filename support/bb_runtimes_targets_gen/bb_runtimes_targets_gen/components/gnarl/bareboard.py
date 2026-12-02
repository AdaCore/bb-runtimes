#
# Copyright (C) 2026, AdaCore
#

"""Bareboard GNARL component."""

from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    IncompatibleComponent,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlBareboard(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        if target.platform != "bb":
            raise IncompatibleComponent()

        self.add_gnarl_sources(
            "hie/s-inttyp.ads",
            "libgnarl/a-interr.ads",
            "hie/a-interr__raven.adb",
            "hie/a-exetim.ads",
            "hie/a-exetim.adb",
            "hie/a-extiin.ads",
            "hie/a-extiin.adb",
            "hie/a-reatim.ads",
            "hie/a-reatim.adb",
            "hie/a-rttiev.ads",
            "hie/a-rttiev.adb",
            "hie/s-bbexti.ads",
            "hie/s-bbexti.adb",
            "hie/s-bbinte.ads",
            "hie/s-bbinte.adb",
            "hie/s-bbprot.ads",
            "hie/s-bbprot.adb",
            "hie/s-bbthqu.ads",
            "hie/s-bbthqu.adb",
            "hie/s-bbthre.ads",
            "hie/s-bbthre.adb",
            "hie/s-bbtiev.ads",
            "hie/s-bbtiev.adb",
            "hie/s-bbtime.ads",
            "hie/s-bcprmu.ads",
            "hie/s-bcprmu.adb",
            "hie/s-interr__raven.ads",
            "hie/s-interr.adb",
            "hie/s-multip.ads",
            "hie/s-multip.adb",
            "hie/s-taprop__bb.adb",
            "hie/s-taprop.ads",
            "hie/s-taspri.ads",
            "hie/s-tpobmu.adb",
            "hie/s-trahoo.ads",
            "hie/s-trahoo.adb",
            "hie/s-osinte.ads",
        )
