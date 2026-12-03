#
# Copyright (C) 2026, AdaCore
#

"""IO exceptions support."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class Ioexce(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_source("a-ioexce.ads", adacore_subdir=Path("libgnat"))
