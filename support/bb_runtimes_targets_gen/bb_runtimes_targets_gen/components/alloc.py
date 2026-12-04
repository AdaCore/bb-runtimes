#
# Copyright (C) 2026, AdaCore
#

"""Memory allocator variants."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class AllocC(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-memory__libc.adb", adacore_subdir=Path("hie"))


class AllocNoTasking(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-memory__zfp.adb", adacore_subdir=Path("hie"))


class AllocNoTaskingCheri(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-memory__zfp_cheri.adb", adacore_subdir=Path("hie"))


class AllocNoCas(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-memory__zfp.adb", adacore_subdir=Path("hie"))


class AllocTasking(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-memory__raven.adb", adacore_subdir=Path("hie"))


class AllocTaskingCheri(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-memory__raven_cheri.adb", adacore_subdir=Path("hie"))


class AllocTaskingNoc(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("s-memory__raven_noc.adb", adacore_subdir=Path("hie"))
