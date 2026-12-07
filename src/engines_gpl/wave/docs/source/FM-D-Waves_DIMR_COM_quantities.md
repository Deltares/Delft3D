# FM-D-Waves DIMR COM quantities

The table covers coupling quantities in the NetCDF COM file, not every auxiliary
file variable. "Used by both" means one component writes the quantity and the
other reads it; individual reads and writes can depend on configuration.
The [draw.io diagram](../include/FM-D-Waves_precice_quantities_schema.drawio)
includes the optional vegetation fields. Its colours describe direct COM exchange, not preCICE adapter
implementation; see the [preCICE mapping table](FM-D-Waves_preCICE_quantities.md).

| Section | Direction | Quantity | NetCDF COM name | Writer to reader |
|---|---|---|---|---|
| **Used by both** | FM to Wave | Bed level | `FlowElem_bl` | FM `bl` to Wave `sif%dps` |
| | FM to Wave | Water level | `s1` | FM `s1` to Wave `sif%s1` |
| | FM to Wave | Horizontal velocity | `ucx`, `ucy` | FM `ucx/ucy` to Wave `sif%u1/v1` |
| | FM to Wave | Wind | `windx`, `windy` | FM `wx/wy` on flow links, averaged to flow nodes, to Wave `sif%windu/windv`; wind must be active |
| | FM to Wave | Vegetation stem density | `rnveg` | FM `rnveg` to Wave `sif%veg`; optional |
| | FM to Wave | Vegetation diameter | `diaveg` | FM `diaveg` to Wave `sif%diaveg`; optional |
| | FM to Wave | Vegetation height | `veg_stemheight` | FM `stemheight` to Wave `sif%veg_stemheight`; optional |
| | Wave to FM | RMS wave height | `hrms` | Wave `fof%hrms` to FM `hwavcom` |
| | Wave to FM | Peak period | `tp` | Wave `fof%tp` to FM `twavcom`; selected period |
| | Wave to FM | Smoothed peak period | `tps` | Wave `fof%tps` to FM `twavcom` when selected instead of `tp` |
| | Wave to FM | Mean direction | `dir` | Wave `fof%dir` to FM `phiwav` |
| | Wave to FM | Wave force | `fx`, `fy` | Wave `fof%fx/fy` to FM `sxwav/sywav` |
| | Wave to FM | Water-body forcing | `wsbu`, `wsbv` | Wave `fof%wsbodyu/v` to FM `sbxwav/sbywav` |
| | Wave to FM | Wave-induced flux | `mx`, `my` | Wave `fof%mx/my` to FM `mxwav/mywav` |
| | Wave to FM | Orbital velocity | `ubot` | Wave `fof%ubot` to FM `uorbwav` |
| | Wave to FM | Surface-breaking dissipation | `dissurf` | Wave `fof%dissip(:,:,2)` to FM `dsurf` |
| | Wave to FM | Whitecapping dissipation | `diswcap` | Wave `fof%dissip(:,:,3)` to FM `dwcap` |
| **Written by one side; not read by the other's online coupling path** | Wave to COM | Total dissipation | `distot` | Wave `fof%dissip(:,:,1)`; no online FM COM read |
| | Wave to COM | Bottom dissipation | `disbot` | Wave `fof%dissip(:,:,4)`; no online FM COM read |
| | Wave to COM | Wavelength | `wlen` | Wave `fof%wlen`; no online FM COM read |

FM's reader selects one field for `twavcom`: `tp` by default, or the code
options `tps` and `rtp`. The Wave NetCDF COM writer supplies `tp` and `tps`,
but not `rtp`; `rtp` in Wave map output is a different file. A selection of
`rtp` therefore does not have a matching field from that COM writer.

Sources: [Wave COM writer](../../packages/io/src/put_wave_fields.f90),
[FM wave read setup](../../../dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/flow_initwaveforcings_runtime.f90),
[Wave map writer](../../packages/io/src/write_wave_map_netcdf.f90),
and [Wave flow reads](../../packages/io/src/get_flow_fields.f90).
