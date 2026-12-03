#
# Copyright (C) 2026, AdaCore
#

"""GNARL core sources shared by every tasking profile."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlCommon(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnarl_source("a-retide.ads", adacore_subdir=Path("libgnarl"))
        self.add_gnarl_sources(
            "a-retide__raven.adb",
            "a-sytaco__xi.ads",
            "a-sytaco__xi.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnarl_source("a-taside.ads", adacore_subdir=Path("libgnarl"))
        self.add_gnarl_sources(
            "a-taside__raven.adb",
            "a-taster.ads",
            "a-taster.adb",
            "s-mufalo.ads",
            "s-mufalo.adb",
            "s-musplo.ads",
            "s-taprob__raven.ads",
            "s-taprob__raven.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnarl_source("s-tarest.ads", adacore_subdir=Path("libgnarl"))
        self.add_gnarl_sources(
            "s-tarest.adb",
            "s-tasdeb__xi.ads",
            "s-tasdeb__raven.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnarl_sources(
            "s-tasinf.ads",
            "s-tasinf.adb",
            "s-tasres.ads",
            "s-tpobmu.ads",
            adacore_subdir=Path("libgnarl"),
        )


class GnarlCommonNoCheri(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnarl_source("s-taskin.adb", adacore_subdir=Path("hie"))


class GnarlCommonCheri(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnarl_source("s-taskin__cheri.adb", adacore_subdir=Path("hie"))
