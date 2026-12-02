#
# Copyright (C) 2026, AdaCore
#

"""Linux GNARL component."""

from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    IncompatibleComponent,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlLinux(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        if target.platform != "linux":
            raise IncompatibleComponent()

        self.add_gnarl_sources(
            "libgnarl/a-reatim.ads",
            "libgnarl/a-reatim.adb",
            "hie/s-multip__raven-default.ads",
            "libgnarl/s-taspri__posix.ads",
            "hie/s-osinte__linux-light-tasking.ads",
            "hie/s-osinte__linux-light-tasking.adb",
            "hie/s-taprop__raven-cert.ads",
            "hie/s-taprop__linux-light-tasking.adb",
            "hie/s-tpopsp__posix-raven-cert.adb",
            "hie/s-musplo.adb",
            "libgnarl/s-tpobmu.adb",
            "libgnarl/s-linux.ads",
            "libgnat/s-c_time.ads",
            "libgnat/s-c_time.adb",
            "libgnat/s-oslock__posix.ads",
        )
