#
# Copyright (C) 2026, AdaCore
#

"""GNARL core sources shared by every tasking profile."""

from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlCommon(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnarl_sources(
            "libgnarl/a-retide.ads",
            "hie/a-retide__raven.adb",
            "hie/a-sytaco__xi.ads",
            "hie/a-sytaco__xi.adb",
            "libgnarl/a-taside.ads",
            "hie/a-taside__raven.adb",
            "hie/a-taster.ads",
            "hie/a-taster.adb",
            "hie/s-mufalo.ads",
            "hie/s-mufalo.adb",
            "hie/s-musplo.ads",
            "hie/s-taprob__raven.ads",
            "hie/s-taprob__raven.adb",
            "libgnarl/s-tarest.ads",
            "hie/s-tarest.adb",
            "hie/s-tasdeb__xi.ads",
            "hie/s-tasdeb__raven.adb",
            "libgnarl/s-tasinf.ads",
            "libgnarl/s-tasinf.adb",
            "libgnarl/s-tasres.ads",
            "libgnarl/s-tpobmu.ads",
        )


class GnarlCommonNoCheri(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnarl_sources(
            "hie/s-taskin.adb",
        )


class GnarlCommonCheri(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnarl_sources(
            "hie/s-taskin__cheri.adb",
        )
