# D-Waves preCICE adapter

Stripped-down copy of the [D-Flow FM preCICE adapter](../../../../../dflowfm/packages/dflowfm_kernel/src/dflowfm_manager/precice_adapter/README.md).
All FM-specific code (meshes, source/sink handling, reading and writing of model data, FM restart check)
has been removed. What remains is the facade / builder / interface / adapter structure and the preCICE
participant lifecycle (`initialize`, `update`, `finalize`).

- [facade.F90](facade.F90): enable flag, lazily created builder and adapter.
- [builder.F90](builder.F90): participant name, config file and MPI settings.
- [interface.F90](interface.F90): abstract lifecycle contract.
- [adapter.F90](adapter.F90): concrete adapter calling the preCICE Fortran API.

The module names are prefixed with `wave_` (e.g. `wave_precice_adapter_facade`), because all
Fortran modules of a Delft3D build share one module directory and the FM adapter uses the unprefixed names.
Types and procedures keep the FM names, so both adapters can be merged into a common place later.

Wiring the adapter into the D-Waves run flow (and the data exchange itself) is not implemented yet.
The unit test is in [test_precice_adapter.f90](../../test/src/test_precice_adapter.f90) and only uses the facade.
