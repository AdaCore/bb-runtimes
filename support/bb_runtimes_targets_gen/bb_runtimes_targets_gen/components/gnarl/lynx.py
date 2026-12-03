#
# Copyright (C) 2026, AdaCore
#

"""LynxOS GNARL component."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    IncompatibleComponent,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlLynx(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        if target.platform != "lynx":
            raise IncompatibleComponent()

        self.add_gnarl_sources(
            "a-reatim.ads",
            "a-reatim.adb",
            adacore_subdir=Path("libgnarl"),
        )
        self.add_gnarl_sources(
            "s-multip__raven-default.ads",
            "s-osinte__lynxos178-light-tasking.ads",
            "s-osinte__lynxos178-light-tasking.adb",
            "s-taprop__raven-cert.ads",
            "s-tpopsp__posix-raven-cert.adb",
            "s-taprop__lynxos178-light-tasking.adb",
            "s-oslock__lynxos178-light-tasking.ads",
            "s-musplo.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnarl_sources(
            "s-tpobmu.adb",
            "s-taspri__lynxos.ads",
            adacore_subdir=Path("libgnarl"),
        )
