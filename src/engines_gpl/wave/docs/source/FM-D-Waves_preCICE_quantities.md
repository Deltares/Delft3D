# FM-D-Waves preCICE quantity translation

These tables follow the row order and labels in the
[draw.io diagram](../include/FM-D-Waves_precice_quantities_schema.drawio).
They show proposed mappings, not a claim that every transfer is implemented
or equivalent across coupling paths.

The diagram's colours describe the **online FM-D-Waves COM exchange**, not
adapter implementation: blue is an exchanged scalar, yellow is exchanged
vector components, and grey is not directly exchanged by both COM
participants. Transfers can depend on configuration. Grey fields may still
have adapter reads, contribute to COM fields, or be used in the PoC. See the
[COM table](FM-D-Waves_DIMR_COM_quantities.md) for the corresponding COM names.

Labels are either current FM adapter IDs or `NetCDF / CF` candidate names.
For candidates, `-` means no CF name was verified; candidates are not
necessarily configured preCICE data names. Direction names depend on the
from/to convention and orientation; wind CF names require grid alignment.

## Locations and meshes

- **FN**: FM flow nodes (cell centres, 2D or 3D); **FL**: FM flow links;
  **SN**: SWAN grid nodes (2D). These denote solver locations, not adapter
  coverage.
- The PoC uses `fm_flow_nodes` and `wave_nodes`, with 2D linear-cell read
  mapping in both directions. FM flow links are not a separate registered
  preCICE mesh in the examined PoC.
- The current FM adapter uses `fm_flow_cells` for 2D quantities and
  `fm_flow_cells_3d` for 3D velocity. The PoC's 2D mapping and Wave's 2D
  velocity input need reconciliation with the adapter's 3D vector.

## FM to D-Waves

| FM variable and location | Diagram preCICE label | D-Waves variable and location | COM colour |
|---|---|---|---|
| `m_flowgeom::bl` (FN, scalar) | `sea_floor_depth_below_geoid` | `sif%dps` (SN) | Blue |
| `m_flow::s1` (FN, scalar) | `sea_surface_height` | `sif%s1` (SN) | Blue |
| `m_flow::ucx`, `ucy`, `ucz` (FN, 3D vector) | `flow_velocity_3d` | `sif%u1`, `v1` (SN, 2D) | Yellow |
| `wx`, `wy` (FL, vector) | `windx, windy / x_wind, y_wind` | `sif%windu`, `windv` (SN) | Yellow |
| `m_vegetation::rnveg` (FN, scalar) | `rnveg / -` | `sif%veg` (SN) | Blue |
| `m_vegetation::diaveg` (FN, scalar) | `diaveg / -` | `sif%diaveg` (SN) | Blue |
| `m_vegetation::stemheight` (FN, scalar) | `veg_stemheight / -` | `sif%veg_stemheight` (SN) | Blue |

The current FM adapter writes the first three IDs, active by default, but has
no wind or vegetation writes. FM averages link-based wind to flow nodes before
writing it in the PoC and writes `windx`/`windy` to COM when wind is active.
Vegetation COM exchange is optional: Wave maps the fields to SWAN and also
uses the maximum diameter and height as constants. The bed representation
requires a sign conversion.

## D-Waves to FM

All Wave variables below are shown on SN. FM targets are on FN; `-` means no
identified FM read in the diagram. Vector rows contain components; the PoC
Wave output uses separate scalars, so combined adapter vectors require packing.

| Wave variable | Diagram preCICE label | FM target | COM colour |
|---|---|---|---|
| `sof%hs` | `hsign / sea_surface_wave_significant_height` | - | Grey |
| `sof%dir` | `dir / -` | `m_waves::phiwav` (COM) | Blue |
| `sof%dirc`, `dirs` (vector) | `wave_significant_height_vector_from_direction` | `m_waves::hwavcom`, `phiwav` | Grey |
| `sof%period` | `sea_surface_wave_period` | `m_waves::twavcom` | Grey |
| `sof%depth` | `depth / sea_floor_depth_below_sea_surface` | - | Grey |
| `sof%fx`, `fy` (vector) | `wave_force` | `m_waves::sxwav`, `sywav` | Yellow |
| `sof%wsbodyu`, `wsbodyv` (vector) | `wave_forcing_term_in_water_body` | `m_waves::sbxwav`, `sbywav` | Yellow |
| `sof%mx`, `my` (vector) | `wave_mass_flux` | `m_waves::mxwav`, `mywav` | Yellow |
| `sof%dissip(:,:,1)` (total) | `distot / -` | - | Grey |
| `sof%dissip(:,:,2)` (surface breaking) | `wave_dissipation_surface_breaking` | `m_waves::dsurf` | Blue |
| `sof%dissip(:,:,3)` (whitecapping) | `wave_dissipation_whitecapping` | `m_waves::dwcap` | Blue |
| `sof%dissip(:,:,4)` (bottom) | `disbot / -` | - | Grey |
| `sof%ubot` | `wave_orbital_velocity` | `m_waves::uorbwav` | Blue |
| `sof%steep` | `steepw / -` | - | Grey |
| `sof%wlen` | `wlength / -` | - | Grey |
| `sof%u` | `veloc-x / -` | - | Grey |
| `sof%v` | `veloc-y / -` | - | Grey |
| `sof%dspr` | `dspr / sea_surface_wave_directional_spread` | - | Grey |
| `sof%rleak` | `leak / -` | - | Grey |
| `sof%qb` | `qb / -` | - | Grey |
| `sof%x` | `x / projection_x_coordinate` | - | Grey |
| `sof%y` | `y / projection_y_coordinate` | - | Grey |
| `sof%rtp` | `rtp / -` | `m_waves::twavcom` (COM option) | Grey |
| `sof%hrms` | `hrms / -` | `m_waves::hwavcom` (COM / PoC) | Blue |
| `sof%tp` | `tp / -` | `m_waves::twavcom` (COM / PoC) | Blue |
| `sof%pdir` | `pdir / -` | `m_waves::phiwav` (PoC, not COM) | Grey |
| `sof%windu` | `windu / x_wind` | - | Grey |
| `sof%windv` | `windv / y_wind` | - | Grey |
| `sof%tps` | `tps / -` | `m_waves::twavcom` (COM option) | Blue |
| `sof%tm02` | `tm02 / sea_surface_wave_mean_period_from_variance_spectral_density_second_frequency_moment` | - | Grey |
| `sof%tmm10` | `tmm10 / sea_surface_wave_mean_period_from_variance_spectral_density_inverse_frequency_moment` | - | Grey |
| `sof%dhsign` | `dhsign / -` | - | Grey |
| `sof%drtm01` | `drtm01 / -` | - | Grey |
| `sof%setup` | `setup / -` | - | Grey |

The current FM adapter implements the eight reads named `wave_significant_height_vector_from_direction`,
`sea_surface_wave_period`, `wave_force`, `wave_forcing_term_in_water_body`,
`wave_mass_flux`, `wave_dissipation_surface_breaking`,
`wave_dissipation_whitecapping`, and `wave_orbital_velocity`; these reads are
inactive by default. PoC targets for `hrms`, `tp`, and `pdir` are not current
adapter reads. Projection-coordinate candidates apply only to projected grids.

FM's COM reader selects one period for `twavcom`: default `tp`, or the code
options `tps` and `rtp`. The Wave COM writer supplies `tp` and `tps`, but not
`rtp`; `rtp` exists in Wave map output, a different file. COM transforms
Wave data, including `hs` into `hrms` and mean period into `tp`. The adapter's
height-vector and period reads are not established as equivalent to those
COM representations.

Sources: [FM wave read setup](../../../dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/flow_initwaveforcings_runtime.f90),
[Wave COM writer](../../packages/io/src/put_wave_fields.f90),
[Wave map writer](../../packages/io/src/write_wave_map_netcdf.f90),
and [Wave flow reads](../../packages/io/src/get_flow_fields.f90).
