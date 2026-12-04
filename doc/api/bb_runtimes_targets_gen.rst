.. Copyright (C) 2025-2026, AdaCore

===========================
bb_runtimes_targets_gen API
===========================

Target base classes
===================

.. autoclass:: bb_runtimes_targets_gen.concrete_infrastructure.target.Target
   :members:
   :undoc-members:
   :inherited-members:
   :special-members: __init__
   :show-inheritance:

.. autoclass:: bb_runtimes_targets_gen.concrete_infrastructure.target.DFBBTarget
   :members:
   :undoc-members:
   :inherited-members:
   :special-members: __init__
   :show-inheritance:

Profile factories
=================

.. autofunction:: bb_runtimes_targets_gen.concrete_infrastructure.profile_factories.none_profile
.. autofunction:: bb_runtimes_targets_gen.concrete_infrastructure.profile_factories.light_profile
.. autofunction:: bb_runtimes_targets_gen.concrete_infrastructure.profile_factories.light_tasking_profile
.. autofunction:: bb_runtimes_targets_gen.concrete_infrastructure.profile_factories.embedded_profile

Component selection
===================

.. autofunction:: bb_runtimes_targets_gen.concrete_infrastructure.profile_components.no_profile_components
.. autofunction:: bb_runtimes_targets_gen.concrete_infrastructure.profile_components.light_components
.. autofunction:: bb_runtimes_targets_gen.concrete_infrastructure.profile_components.light_tasking_components
.. autofunction:: bb_runtimes_targets_gen.concrete_infrastructure.profile_components.embedded_components

Engine interface and target registration
========================================

.. autodata:: bb_runtimes_targets_gen.concrete_infrastructure.engine_interface.engine_interface
   :no-value:

.. autoclass:: bb_runtimes_targets_gen.concrete_infrastructure.def_gpr_xml_gen.RuntimeXmlSource
   :members:

.. autodata:: bb_runtimes_targets_gen.targets.TARGETS
   :no-value:

Run ``python -m bb_runtimes_targets_gen.targets --list-targets`` to list the
registered targets and their runtime profiles.

Components used in the guides
=============================

.. autoclass:: bb_runtimes_targets_gen.targets.aarch64.Aarch64Arch
.. autoclass:: bb_runtimes_targets_gen.targets.aarch64.MorelloArch
.. autoclass:: bb_runtimes_targets_gen.components.target_default_switches.TargetDefaultSwitchesComponent
.. autoclass:: bb_runtimes_targets_gen.components.fpu.Fpu
.. autoclass:: bb_runtimes_targets_gen.components.gnarl.timer.GnarlTimer32
.. autoclass:: bb_runtimes_targets_gen.components.gnarl.pikeos.GnarlPikeos
