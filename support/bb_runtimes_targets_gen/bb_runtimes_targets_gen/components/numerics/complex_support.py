#
# Copyright (C) 2026, AdaCore
#

"""Complex types support for the math library."""

from pathlib import Path
from typing import override

from rts_prebuilder.abstract_infrastructure import (
    AbstractTarget,
    Profile,
    SourcesAndFlagsComponent,
)


class MathComplex(SourcesAndFlagsComponent):
    @override
    def contribute(self, target: AbstractTarget, profile: Profile) -> None:
        self.add_gnat_sources(
            "a-ncelfu.ads",
            "a-ngcefu.ads",
            "a-ngcefu.adb",
            "a-ngcoty.ads",
            adacore_subdir=Path("libgnat"),
        )
        self.add_gnat_source("a-ngcoty__ada.adb", adacore_subdir=Path("hie"))
        self.add_gnat_sources(
            "a-nlcefu.ads",
            "a-nlcoty.ads",
            "a-nllcef.ads",
            "a-nllcty.ads",
            "a-nscefu.ads",
            "a-nscoty.ads",
            "a-nucoty.ads",
            adacore_subdir=Path("libgnat"),
        )
