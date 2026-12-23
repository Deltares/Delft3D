# D-Waves preCICE adapter

Stripped-down implementation based on the [D-Flow FM preCICE adapter](../../../../../dflowfm/packages/dflowfm_kernel/src/dflowfm_manager/precice_adapter/adapter.F90).
The adapter provides wave-field writing but does not yet read flow data. It includes the builder/adapter
pair and the preCICE participant lifecycle
(`initialize`, `read_data`, `write_data` and `finalize`). `write_data` also advances preCICE. The generic parts (adapter interface and facade) live in the
[shared library](../../../../../../utils_lgpl/precice_adapter_common).
Initialization reports success through the shared interface; finalization is safe if no participant was created.

- [builder.F90](builder.F90): concrete builder (participant name, config file and MPI settings) that builds the adapter.
- [adapter.F90](adapter.F90): concrete adapter calling the preCICE Fortran API.

The module names of the builder and adapter are prefixed with `wave_` (e.g. `wave_precice_adapter_builder`),
to distinguish them from the corresponding `fm_` modules in the shared Fortran module directory.

The adapter is wired into the D-Waves run flow in [wave_main.f90](../wave_main.f90) (read -> run -> write per coupling window).
The adapter sets the mesh with the active points of the first SWAN grid. In D-Flow FM,
`--precice:coupling=d-waves` skips COM-file input without enabling field exchange.
D-Waves writes wave fields on `dwaves_2d_nodes` before advancing preCICE; D-Waves reading and FM field exchange
for this coupling remain inactive. The `dwaves` participant must declare `write-data` for all eight quantities
on this mesh:

| Quantity | Type |
| --- | --- |
| `wave_significant_height_vector_from_direction` | vector |
| `wave_estimated_peak_period` | scalar |
| `wave_force` | vector |
| `wave_forcing_term_in_water_body` | vector |
| `wave_mass_flux` | vector |
| `wave_orbital_velocity` | scalar |
| `wave_dissipation_surface_breaking` | scalar |
| `wave_dissipation_whitecapping` | scalar |

In preCICE mode, D-Waves ignores MDW settings for COM files and FLOW field input, with a warning.
The configuration must not request initial field data. On the FM side, bare `--precice` also performs no field exchange.
The FM command line derives generic capabilities from the selected coupling partner (`m_precice_coupling_settings`); runtime code does not branch on partner names.
Coupling to `c-sumo` enables FM flow-field writing and source/sink reading; this adapter requires neither.
The tests in [test_precice_adapter.f90](../../test/src/test_precice_adapter.f90) check the D-Waves builder
and test the common facade lifecycle using a test adapter.
