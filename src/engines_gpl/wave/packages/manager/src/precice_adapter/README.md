# D-Waves preCICE adapter

Stripped-down implementation based on the [D-Flow FM preCICE adapter](../../../../../dflowfm/packages/dflowfm_kernel/src/dflowfm_manager/precice_adapter/adapter.F90).
All engine-specific code (source/sink handling, reading and writing of model data, and the FM restart check)
has been removed. What remains is the builder/adapter pair and the preCICE participant lifecycle
(`initialize`, `read_data`, `write_data` and `finalize`). `write_data` also advances preCICE. The generic parts (adapter interface and facade) live in the
[shared library](../../../../../../utils_lgpl/precice_adapter_common).
Initialization reports success through the shared interface; finalization is safe if no participant was created.

- [builder.F90](builder.F90): concrete builder (participant name, config file and MPI settings) that builds the adapter.
- [adapter.F90](adapter.F90): concrete adapter calling the preCICE Fortran API.

The module names of the builder and adapter are prefixed with `wave_` (e.g. `wave_precice_adapter_builder`),
to distinguish them from the corresponding `fm_` modules in the shared Fortran module directory.

The adapter is wired into the D-Waves run flow in [wave_main.f90](../wave_main.f90) (read -> run -> write per coupling window).
The adapter sets the mesh with the active points of the first SWAN grid. D-Flow FM always reads sources and sinks,
so D-Waves also provides a sources/sinks mesh with one dummy vertex. The reading and writing of the model data is not implemented yet.
The tests in [test_precice_adapter.f90](../../test/src/test_precice_adapter.f90) check the D-Waves builder
and test the common facade lifecycle using a test adapter.
