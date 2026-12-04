#
# Copyright (C) 2026, AdaCore
#

"""'Value support for floating-point types."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ValueFloat(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-valrea.ads",
            "s-valrea.adb",
            "s-valflt.ads",
            "s-vallfl.ads",
            "s-valllf.ads",
            adacore_subdir=Path("libgnat"),
        )
