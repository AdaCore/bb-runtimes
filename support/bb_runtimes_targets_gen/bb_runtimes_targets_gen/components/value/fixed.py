#
# Copyright (C) 2026, AdaCore
#

"""'Value support for ordinary fixed-point types."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ValueFixed(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-valuef.ads",
            "s-valuef.adb",
            "s-vafi32.ads",
            adacore_subdir=Path("libgnat"),
        )


class ValueFixedLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-vafi64.ads", adacore_subdir=Path("libgnat"))


class ValueFixedLLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-vafi128.ads", adacore_subdir=Path("libgnat"))
