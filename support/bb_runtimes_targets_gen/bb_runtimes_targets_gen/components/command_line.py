#
# Copyright (C) 2026, AdaCore
#

"""Ada.Command_Line support."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class CommandLine(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "a-comlin.ads",
            "a-comlin.adb",
            adacore_subdir=Path("libgnat"),
        )
        self.add_gnat_sources(
            "argv.c",
            "runtime.h",
        )
