# D-Waves preCICE adapter

Stripped-down implementation based on the [D-Flow FM preCICE adapter](../../../../../dflowfm/packages/dflowfm_kernel/src/dflowfm_manager/precice_adapter/README.md).
All engine-specific code (meshes, source/sink handling, reading and writing of model data, and the FM restart check)
has been removed. What remains is the builder/adapter pair and the preCICE participant lifecycle
(`initialize`, `update`, `finalize`). The generic parts (adapter interface and facade) live in the
[shared library](../../../../../../utils_lgpl/precice_adapter_common).

- [builder.F90](builder.F90): concrete builder (participant name, config file and MPI settings) that builds the adapter.
- [adapter.F90](adapter.F90): concrete adapter calling the preCICE Fortran API.

The module names of the builder and adapter are prefixed with `wave_` (e.g. `wave_precice_adapter_builder`),
because all Fortran modules of a Delft3D build share one module directory and other engines use the unprefixed names.
Types and procedures keep the same names, so the engine adapters can be merged later.

Wiring the adapter into the D-Waves run flow (and the data exchange itself) is not implemented yet.
The unit test is in [test_precice_adapter.f90](../../test/src/test_precice_adapter.f90) and uses the common facade with the D-Waves builder and adapter.
