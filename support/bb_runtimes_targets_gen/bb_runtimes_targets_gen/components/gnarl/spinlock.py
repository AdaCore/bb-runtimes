#
# Copyright (C) 2026, AdaCore
#

"""Spinlock implementation GNARL components."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class GnarlSpinlockGcc(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnarl_source("s-musplo.adb", adacore_subdir=Path("hie"))


class GnarlSpinlockLeon(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        platform = target.platform
        match platform:
            case "bb":
                self.add_gnarl_source("s-musplo__leon.adb", adacore_subdir=Path("hie"))
