#
# Copyright (C) 2025-2026, AdaCore
#

from pathlib import Path
from typing import override

from .resolver_core import SourcePathResolver
from .resolvers import RuntimeInstallationResolutionStep, SearchPathsResolutionStep
from .resolvers import adacore_internal as adacore_internal_resolver


class DefaultSourcePathResolver(SourcePathResolver):
    """Resolve sources using the configured checkouts and source search paths.

    The resolver tries these steps in order and returns the first match.

    1. :class:`.adacore_internal.GnatDirManifestResolutionStep` searches
       manifest-listed files in the root of the internal GNAT checkout.
    2. :class:`.adacore_internal.GnatDirLibsResolutionStep` searches the internal
       GNAT checkout subdirectory specified by ``adacore_subdir``.
    3. :class:`.SearchPathsResolutionStep` searches each configured source
       directory for the requested relative path.
    4. :class:`.adacore_internal.GccDirResolutionStep` searches the internal GCC
       checkout and uses ``adacore_subdir`` when supplied.
    5. :class:`.RuntimeInstallationResolutionStep` searches compatible
       installed runtimes.
    """

    search_paths_resolver: SearchPathsResolutionStep
    """
    Instance of the search paths resolution step used by this resolver.
    This attribute is exposed to be able to add search paths later
    using the `add_search_paths` method.
    """

    runtime_installation_resolver: RuntimeInstallationResolutionStep
    """Instance of the resolution step for installed runtime roots.

    Call ``runtime_installation_resolver.add_search_paths()`` to register
    additional compatible runtime roots for fallback lookup.
    """

    def __init__(self) -> None:
        # We keep a ref on the search paths resolver to be able to add paths later
        self.search_paths_resolver = SearchPathsResolutionStep()
        self.runtime_installation_resolver = RuntimeInstallationResolutionStep()

        super().__init__(
            steps=[
                adacore_internal_resolver.GnatDirManifestResolutionStep(),
                adacore_internal_resolver.GnatDirLibsResolutionStep(),
                self.search_paths_resolver,
                adacore_internal_resolver.GccDirResolutionStep(),
                self.runtime_installation_resolver,
            ]
        )

    @override
    def add_search_paths(self, *paths: Path, add_to_start: bool = False) -> None:
        """Register directories for exact lookup and installed runtime fallback.

        :param paths: Search directories in priority order, including any compatible runtime roots.
        :param add_to_start: Reserved. This resolver appends the directories.
        """
        self.search_paths_resolver.add_search_paths(*paths)
        self.runtime_installation_resolver.add_search_paths(*paths)
