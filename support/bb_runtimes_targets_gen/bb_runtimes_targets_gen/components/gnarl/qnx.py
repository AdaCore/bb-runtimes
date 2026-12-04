#
# Copyright (C) 2026, AdaCore
#

"""QNX GNARL component."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    IncompatibleComponent,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlQnx(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        if target.platform != "qnx":
            raise IncompatibleComponent()

        self.add_gnarl_sources(
            "a-reatim.ads",
            "a-reatim.adb",
            adacore_subdir=Path("libgnarl"),
        )
        self.add_gnarl_source("s-multip__raven-default.ads", adacore_subdir=Path("hie"))
        self.add_gnarl_source("s-taspri__posix.ads", adacore_subdir=Path("libgnarl"))
        self.add_gnarl_sources(
            "s-osinte__qnx-light-tasking.ads",
            "s-osinte__qnx-light-tasking.adb",
            "s-oslock__qnx-light-tasking.ads",
            "s-taprop__raven-cert.ads",
            "s-taprop__qnx-light-tasking.adb",
            "s-tpopsp__posix-raven-cert.adb",
            "s-musplo.adb",
            adacore_subdir=Path("hie"),
        )
        self.add_gnarl_source("s-tpobmu.adb", adacore_subdir=Path("libgnarl"))
        self.add_gnarl_sources(
            "s-c_time.ads",
            "s-c_time.adb",
            adacore_subdir=Path("libgnat"),
        )
