#
# Copyright (C) 2026, AdaCore
#

"""Static constructors/destructors support."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class CtorsDtors(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "s-libc.ads",
            "s-libc.adb",
            adacore_subdir=Path("hie"),
        )


class CtorsDtorsC(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-liinfi__c.adb", adacore_subdir=Path("hie"))


class CtorsDtorsDefault(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-liinfi.adb", adacore_subdir=Path("hie"))
