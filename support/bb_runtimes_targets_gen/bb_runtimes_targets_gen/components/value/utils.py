#
# Copyright (C) 2026, AdaCore
#

"""Shared 'Value support utilities."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class ValueUtils(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-valuti.ads",
            "s-valuti.adb",
            adacore_subdir=Path("libgnat"),
        )
