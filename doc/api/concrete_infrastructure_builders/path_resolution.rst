.. Copyright (C) 2025-2026, AdaCore

===============
Path Resolution
===============

Components name sources by relative path. A resolver turns each one into a file
on disk, and records what it did so the install carries an auditable resolution
record.

SourcePathResolver
==================

.. autoclass:: rts_prebuilder.abstract_infrastructure.SourcePathResolver
   :members:
   :exclude-members: _*
   :special-members: __init__
   :show-inheritance:

DefaultSourcePathResolver
=========================

.. autoclass:: rts_prebuilder.abstract_infrastructure.DefaultSourcePathResolver
   :members:
   :exclude-members: _*
   :special-members: __init__
   :show-inheritance:

.. code-block:: python

   from pathlib import Path

   engine_interface.path_resolver_instance.add_search_paths(
       Path("/path/to/your-target-sources"),
       Path("/path/to/preinstalled-runtime"),
   )

Resolution steps
================

A resolver is a chain of steps. Subclass ``SourcePathResolver`` with your own
chain only when the default one does not fit.

.. autoclass:: rts_prebuilder.abstract_infrastructure.AbstractResolutionStep
   :members:
   :exclude-members: _*
   :special-members: __init__
   :show-inheritance:

.. autoclass:: rts_prebuilder.abstract_infrastructure.common.resolvers.adacore_internal.GnatDirManifestResolutionStep

.. autoclass:: rts_prebuilder.abstract_infrastructure.common.resolvers.adacore_internal.GnatDirLibsResolutionStep

.. autoclass:: rts_prebuilder.abstract_infrastructure.common.resolvers.SearchPathsResolutionStep

.. autoclass:: rts_prebuilder.abstract_infrastructure.common.resolvers.adacore_internal.GccDirResolutionStep

.. autoclass:: rts_prebuilder.abstract_infrastructure.common.resolvers.RuntimeInstallationResolutionStep

.. autodata:: rts_prebuilder.abstract_infrastructure.OutcomeDescription

Resolution records
==================

.. autoclass:: rts_prebuilder.abstract_infrastructure.common.resolver_core.ResolutionRecord
   :members:
   :exclude-members: _*
   :special-members: __init__
   :show-inheritance:

.. autoclass:: rts_prebuilder.abstract_infrastructure.common.resolver_core.GitMetadata
   :members:
   :exclude-members: _*
   :special-members: __init__
   :show-inheritance:
