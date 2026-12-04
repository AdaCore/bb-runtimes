#
# Copyright (C) 2026, AdaCore
#

"""'Value support for decimal fixed-point types."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ValueDecimal(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-valued.ads",
            "s-valued.adb",
            "s-vade32.ads",
            adacore_subdir=Path("libgnat"),
        )


class ValueDecimalLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-vade64.ads", adacore_subdir=Path("libgnat"))


class ValueDecimalLLL(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-vade128.ads", adacore_subdir=Path("libgnat"))
