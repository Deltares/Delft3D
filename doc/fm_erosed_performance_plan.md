# UNST-7863: speeding up `fm_erosed`

## Scope and hand-off

- Branch: `fm/bugfix/UNST-7863_fm_erosed_speed`.
- Investigation date: 2026-12-14.
- Source baseline: `5b421ddca43716e876c6936504c0cc20ea9c0466`.
- Deliverable: measurements, source/compiler evidence, staged implementation, and
  validation status. The implementation includes selected Step 2, 3, and 5
  changes plus conditional allocation of the pure-1D area workspace; their full
  acceptance gates remain open.
- The implementation proceeded before the proposed Step 1 characterization
  tests were added. Treat those tests and the remaining acceptance gates below
  as follow-up work, not as completed validation.
- Step PK now includes the compact PK caller and a batched kernel-floor
  measurement. Next: transfer the proven savings into general predicates before
  further general changes; the remaining Step PK validation gates stay open.
- Check off a step only after recording its revision, exact validation commands,
  comparison results, timings, and remaining limitations in this document.

The strongest candidates are repeated transport-parameter dispatch, avoidable
formula-independent preparation, scratch allocation, and pointer/stride-limited
array kernels. Their individual runtime costs have **not** yet been measured.
Do not treat their ordering below as a sampled hotspot ranking or promise a
particular speedup.

## 1. Measurements obtained

### Environment and provenance

Existing local Release installation:
`build_fm-suite_release/install`, reached through the existing TestBench
`data/engines/teamcity_artifacts/lnx64` symlink. Neither was rebuilt or replaced.
The installed kernel reports `1.2.184.Unknown`, so its exact source revision
cannot be certified from the version string. The source revision above identifies
the inspected code, **not** a proven build revision.

- Intel Core i7-12800HX, 24 logical CPUs, x86-64, Linux/WSL2.
- Compiler available: Intel `ifx` 2026.1.1.
- CMake cache says Release; the actual generated kernel
  [compiler flags][flags] use **`-O2 -assume recursion -qopenmp`**, not the cache's
  generic `-O3` Release default. Use actual target flags when reproducing.
- One simulation at a time; `OMP_NUM_THREADS=1`, `MKL_NUM_THREADS=1`,
  `OPENBLAS_NUM_THREADS=1`. For SWAN also set `OMP_NUM_THREADS_SWAN=1`.
- Shared development host, no CPU affinity or exclusive CPU reservation.
- SHA-256, installed `lib/libdflowfm.so`:
  `485d5fa89314f55566ead972f44cda8b2150dda6bbfd803ac3646d82d39901b4`.
- SHA-256, installed `bin/dimr`:
  `442c06148b9152726474ba9770fc647279c9123b4f69c6112ad3d396c817c083`.

### Important timer limitation

The [caller][caller] times `fm_erosed` using `handle_extra(88)`, labelled
`Erosed_call`. However, [fm_bott3d][bott3d] also accumulates into the **same timer**
for bed-slope/availability adjustments, nodal relations, avalanching and summing
edge transports. The numbers below are this **aggregate**, not exclusive
`fm_erosed` time. The broader `IEROSED` timer is not an exclusive substitute:
it also wraps velocity reconstruction, flocculation, settling and flux accounting.

Read `total time in timeloop (h)` from the diagnostic file and multiply by 3600.
TestBench's `Runtime` is a different measurement; it includes startup/teardown,
and must not be used as if it were the sediment timer.

### Executed TestBench comparisons

All seven morphology-module cases below passed every configured reference check.
Mesh sizes are saved map face counts, not `ndx_mor` including boundary/ghost cells.

| Test case suffix (`e02_f022_...`) | Exercised path | Faces / fractions | Repeats | `Erosed_call` seconds | Time loop seconds |
| --- | --- | --- | --- | --- | --- |
| `c07_sedimentavailability` | 2D, Van Rijn `-1`, suspended + bedload | 100 / 1 | 3 | 5.0162, 4.9403, 4.6685 | 18.4334, 18.0344, 16.8960 |
| `c33_graded_sediment_ConcBc` | 2D, Van Rijn `-1`, two sand fractions | 100 / 2 | 3 | 2.2547, 1.8796, 1.9196 | 5.7318, 4.7535, 4.7790 |
| `c34_erosilt` | 2D, cohesive `-3`, no bedload | 250 / 1 | 3 | 0.7763, 0.6632, 0.7399 | 6.2405, 4.6621, 5.5562 |
| `c02_trench_EH` | 2D, formula `1`, suspended + bedload | 495 / 1 | 1 | 3.2810 | 8.4299 |
| `c400_hanneke_struiksma_coarse` | 2D, formula `4`, bedload-only, layered graded bed/restart | 240 / 2 | 1 | 19.5106 | 44.1704 |
| `c106_flow_wave_morpho_straightcoast` | 2D, Van Rijn `-2`, coupled SWAN | 3520 / 1 | 1 | 31.1061 | 382.9111 |
| `e02_f039_c03_concentration_buildup_channel_algebraic_10lyrs` (full name) | 3D, 10 layers, Van Rijn `-1` | 60 / 1 | 1 | 0.3948 | 3.4186 |

Timestep counts: c07 28,829; c33 6,244; c34 2,898; c02 4,998;
c400 47,618; c106 2,185; f039/c03 3,743. These are simulation timesteps,
not instrumented routine-call counts.
Median aggregate sediment shares for the repeated cases are approximately
27%, 40%, and 13%, respectively. c400's single-run share is about 44%.
The wave case's share is only about 8%; accelerating sediment alone will not
remove its coupled-wave cost. The 3D case's aggregate is too short for reliable
micro-optimization timing, but useful for correctness coverage.

The repeat spread is substantial (especially c33/c34). These are useful baseline
orders of magnitude, **not** evidence that a small optimization has succeeded.
The small meshes also fit in cache and do not establish large-mesh bandwidth cost.

Also executed `e02_f022_c302_sedimentmodelnr2_3VR`: all seven checks passed, but
its input selects **SedimentModelNr=2**, not the morphology-module path under
investigation. It has no `Erosed_call` measurement and must be excluded from this
routine's performance/coverage claims. Names containing "sediment" are insufficient.

### Reproduction

Run from the repository root unless a `cd` is shown. TestBench dependencies were
already installed in its virtual environment. Cached data were used without
changing input files or reference outputs.

```bash
cd test/deltares_testbench
source .venv/bin/activate
export OMP_NUM_THREADS=1 OMP_NUM_THREADS_SWAN=1
export MKL_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1

python TestBench.py --compare \
  --config configs/dimr/dimr_dflowfm_lnx64.xml \
  --filter testcase=e02_f022_c07_sedimentavailability,e02_f022_c33_graded_sediment_ConcBc,e02_f022_c34_erosilt \
  --skip-download all

python TestBench.py --compare \
  --config configs/dimr/dimr_dflowfm_lnx64.xml \
  --filter testcase=e02_f022_c02_trench_EH,e02_f022_c400_hanneke_struiksma_coarse,e02_f022_c302_sedimentmodelnr2_3VR \
  --skip-download all

python TestBench.py --compare \
  --config configs/dimr/dimr_dmorphology_validation_lnx64.xml \
  --filter testcase=e02_f039_c03_concentration_buildup_channel_algebraic_10lyrs,e02_f022_c106_flow_wave_morpho_straightcoast \
  --skip-download all
```

Result: first command passed 19 configured checks on each of three runs; second
passed 22 checks, including the seven legacy-path checks excluded above.
Third command passed 12 checks (nine wave, three 3D). The initially uncached
wave/3D inputs and platform-appropriate references were fetched successfully
with `dvc pull` in the same activated environment. On a fresh checkout, omit
`--skip-download all` or fetch the corresponding `input.dvc` and
`reference_lnx64.dvc` (wave) / `reference_win64.dvc` (3D) first.

Repeats 2/3 of the first command additionally used `--log-level WARNING`.
Their per-check tables were suppressed; failure reporting remains at ERROR.
A subsequent normal INFO-level rerun preserved another complete set of 19 OK
results and model outputs; its timings are not included in the three-repeat table.
No `--parallel`: that option would confound timing.

The first config maps the f022 names to
`data/cases/e02_dflowfm/f022_morphology_2D/<suffix>/`.
Diagnostics are under `input_work/dflowfmoutput/`, except c400, which uses
`input_work/DFM_OUTPUT_struiksma99/`. The validation config maps c106 to the
same f022 family (diagnostic under `input_work/fm/output/`) and the 3D case to
`data/cases/e02_dflowfm/f039_morphology_3d/c03_concentration_buildup_channel_algebraic_10lyrs/`
(diagnostic under `input_work/dflowfmoutput/`).

An initial wave run was deliberately stopped after observing that SWAN used
many threads despite `OMP_NUM_THREADS=1`. Its launcher unsets that variable
unless `OMP_NUM_THREADS_SWAN` is provided. Only the completed, controlled rerun
above is included in the measurements. Copy diagnostics and comparison summaries
before rerunning: TestBench replaces working outputs and its main log.
An attempted postprocess-only invocation with `--skip-run --skip-download all`
failed because the expected result files were absent after work-folder preparation.
The normal INFO-level rerun above restored and verified those outputs. Do not
assume those flags preserve existing DVC work outputs. Also inspect the result
table: this failed postprocess attempt returned process exit code zero.

### Compiler evidence for the pointer concern

An isolated compilation of the unchanged source succeeded using the installed
build's module files. Object/module/report output went outside the build tree;
the executable and installed library were untouched.

```bash
# Run in an empty scratch directory, not the shared build/module directory.
mpiifx \
  -I/workspaces/Delft3D/build_fm-suite_release/fortran_module_dir \
  -module . -fPIC -diag-disable 10448 -assume recursion -O2 -qopenmp \
  -qopt-report=3 -qopt-report-file=fm_erosed.optrpt \
  -c /workspaces/Delft3D/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90 \
  -o fm_erosed.o
```

Selected report observations, using current source line numbers:

- Resets such as `seddif` (373), `sbcx` (384), and `sxtot`/`sytot` (395/396):
  remark **15335**, "vectorization possible but seems inefficient"; unrolled
  scalar loops. This supports investigating shape/stride exposure, but does
  **not** prove that overlap between separate arrays caused those reset decisions.
- `maxval/minval(u_to_umain)` (313): remark **15344**, assumed dependencies.
- `sinkse += sour_im` (1418): dependency multiversioning and a scalar fallback.
- Neighbour-scatter loops for roughness/stress and slopes (473 and 643) also
  report dependencies. Here different links genuinely update the same cell:
  non-aliasing arguments alone cannot make these independent.
- Some arithmetic already vectorizes, e.g. the velocity product at 306.

Thus the pasted image identifies a real *class* of concern, not a sufficient
diagnosis for every loop in this routine. Use reports plus measured time and,
where possible, disassembly; do not blanket-add SIMD directives or global
no-alias flags.

## 2. Source findings and optimization opportunities

### A. Scratch lifetime and unnecessary allocation

[Allocation block][allocation], local declarations at 240, and tail at 1377:

- Twelve local allocatable arrays are allocated per active call: `dzdx`, `dzdy`,
  `localpar`, `ua`, `va`, `z0rouk`, `z0curk`, `deltas`, `u1_tmp`, `ucxq_tmp`,
  `ucyq_tmp`, `evel`. Local allocatables are automatically deallocated on return;
  absence of an explicit `deallocate` is **not** a leak.
- The `.not. allocated(u1_tmp)` guard does not retain storage across calls.
- `deltas` is used only in 3D; `z0rouk` is consumed as total roughness only with
  active waves; `evel` is needed only for applicable sand-mud interactions.
- Initial velocity scratch extents are `lnx`/`ndx`, whereas actual arrays can
  have `lnkx`/`ndkx` entries in 3D. Whole-allocatable assignment can consequently
  resize them again. [Morphology velocities][velocity-allocation] are allocated
  at `ndkx`. Distinguish morphology and flow dimensions, including 1D extensions.
- Before the current candidate, [setucxqucyq_mor][velocities] allocated
  `area(ndx)` and initialized active entries on every call. The candidate does
  both only for the FM pure-1D branch that reads the array; FM 2D/3D and SRE
  calls skip this unused workspace and initialization scan.

Prefer FM-owned, model-lifetime allocatable scratch with explicit sizing and
cleanup over unscoped `SAVE` locals. Reuse must cover initialize/finalize,
restart/reload, different mesh/layer/fraction counts and multiple model instances.
It must not accidentally turn a currently call-local buffer into shared mutable
thread state.

Allocation handling is coupled to this refactor: `u1_tmp` allocation writes
`ierr` but subsequent checks use `istat`; initialization precedes the final
failure check; `evel` allocation status is not checked before use. Preserve or
improve explicit error reporting, not success-shaped fallbacks.

### B. Parameter dispatch inside cell x fraction loop

At [get_transport_parameters][parameters], every evaluation loops over `npar`
and calls `get_one_transport_parameter` for each entry, even for constants.
The work scales as active cells x fractions x parameters x timesteps.
The caller also repeatedly packs physical values and DLL arguments.

Separate constant, time-dependent and spatial inputs. Assemble a per-fraction
base once per applicable update, then overlay spatial inputs and copy into
writable call-local formula parameters. **Do not reuse the mutated output as
the next cell's input**: [tranb4][tranb4] explicitly overwrites `par` with
`MISSING_VALUE` and diagnostic outputs. Preserve requested parameter output,
spatial overrides, time-series interpolation and plugin-visible values.

Hoist DLL capacity checks outside the active-cell loop without changing
initialization/error semantics. Their branch cost is probably secondary to
parameter calls and memory traffic; measure it rather than prioritizing it alone.

### C. Compute only required physics, conservatively

The [cell preparation][cells] precedes dispatch to `erosilt`/`eqtran`:
maximum neighbour slope, characteristic/mean/bed velocities, roughness, reference
height, salinity/temperature and the full DLL payload are prepared broadly.
The [grain statistics][grains] and [slope sweeps][slopes] also run before knowing
which transport formula needs their results.

Start with simple, verified predicates using existing transport-type helpers,
not a second incompatible definition of "sand":

| Candidate | Safe condition to establish before skipping |
| --- | --- |
| Cell maximum slope scan | No fraction can call `erosilt`; also account for external erosion routines |
| `deltas` work/storage | No 3D velocity selection uses it |
| Wave roughness and asymmetry work | No active wave-dependent formula or downstream consumer needs it |
| Extra grain statistics/percentiles | Neither formulas, hiding/exposure, bed-layer settings nor output need them |
| Suspended profiles/diffusion/source preparation | Transport type and actual formula do not need them |
| Centre/link slopes | No formula, mud erosion, later slope correction, avalanching, berm transport or output consumes them |

Formula `4` needs far less than the generic interface, but **still needs**
effective velocity/roughness and hiding/exposure; do not remove current roughness
simply because waves are absent. Likewise a total-load fraction using a Van Rijn
formula may still internally compute suspended transport and add it to bedload:
`suspfrac=.false.` alone is not a valid universal shortcut.

Use the union of requirements across **all** fractions and downstream consumers.
Unknown/user-defined formulas retain the complete legacy payload by default.
Introduce only predicates needed by the first measured optimization, rather
than a speculative framework for all formulas.
Do not skip a bare cell solely because its sediment fraction or availability
factor is zero: bedload capacity, upwind selection and later slope/donor
availability treatment are separate stages.

### D. Reset traffic, pointer descriptors and data layout

The [reset section][resets] clears sources, diffusion, equilibrium concentration,
current/wave transports and centre/edge totals on every call, regardless of
whether a branch later overwrites or uses them. Many are module pointer aliases
to separately allocated arrays in [sedtra_type][sedtra].

- Isolate a small measured reset/arithmetic kernel with explicit-shape,
  non-pointer dummy arguments and correct intents, after proving its actual
  arrays do not overlap. Keep the helper free of accesses to the same storage
  through module aliases. Compare the compiler report before/after.
- `CONTIGUOUS` communicates layout, **not** non-aliasing. Do not promise
  contiguity for slices without proving it; avoid hidden packing/copy-back.
- A single-array scalar fill is more directly affected by unknown stride and
  code-generation cost than by overlap with another array.
- Preserve zeros for dry/shallow cells, skipped fractions, disabled terms,
  boundary/ghost cells, NetCDF output and later bed update/transport readers.
  Allocated zero-length suspended arrays in bedload-only models are not a
  large reset cost; measure actual extents.
- Keep cell index innermost for standalone `(cell,fraction)` sweeps. The main
  cell-outer/fraction-inner loop trades cell preparation reuse against strided
  fraction access. Do not blindly interchange the whole loop.

Removing shared arrays entirely is a separate, higher-risk change than avoiding
a local calculation: common allocation, output and cleanup currently expect them.
First retain their external shape and zero/default semantics.

### E. Roughness, reconstruction and irregular traversal

The [roughness loop][roughness] evaluates `get_chezy` and `exp` for each
cell-adjacent link. A normal interior link is visited from both sides with the
same link inputs. Compute link roughness once per call, then gather to cells
in the existing neighbour order if timings justify the extra scratch/traffic.
Do not cache across timesteps unless velocity, depth, friction, vegetation and
trachytope invalidation are accounted for.

The [velocity helper][velocities] does more than a copy: pure-1D/SRE handling,
maximum-water-depth logic, boundary projection, `hs_mor`, and in one 2D boundary
branch an assignment to `bl`. The comments in `fm_erosed` saying velocity
temporaries are only used in 3D are not reliable: the 2D cell path also reads
`ucxq_tmp(nm)`/`ucyq_tmp(nm)`. Split responsibilities only after characterization;
do not simply remove the call or the copies.

`init_1dinfo` already has an initialized guard and immediately exits outside
pure 1D. It is not evidence of recurring allocation in ordinary 2D runs.

### F. Parallelism is deliberately last

The fraction/cell loop shares DLL payload arrays, `localpar`, vertical scratch,
formula diagnostics, and quantities such as per-fraction `dstar` in spatial-D50
models. Formula ordering also affects last-written cell outputs such as `ust2`
and velocity asymmetry. Mesh scatter loops contain actual collisions.

First remove avoidable serial work. Only then consider cell blocking/SIMD or
OpenMP for a narrow built-in formula with thread-local state and proved
dependencies. External routines/plugins and time-table caches need a separate
thread-safety decision. Do not parallelize the existing loop with directives alone.

## 3. Staged implementation and test-first gates

### [~] Step PK (first) - Partheniades-Krone-only upper bound

**Prerequisite:** the exclusive `handle_extra(90)` timer from Step 0.
**Deliverable:** measured answers to two questions, before further general work:

1. How fast is `fm_erosed` on a mud-only Partheniades-Krone model if it computes
   only the quantities that formulation needs?
2. What would be gained if `fm_erosed` supported **only** this transport
   relation, i.e. what is the cost of the generic machinery for such a model?

**Test cases.** `e02_f022_c34_erosilt` (primary) and `e02_f022_c65_erosilt_unstruc`,
both in `configs/include/dimr_dflowfm_all_but_validation_cases.xml`
(run via `configs/dimr/dimr_dflowfm_lnx64.xml`). Each has one `SedTyp = mud`
fraction with the default cohesive formula `iform = -3`, 2D, no waves, no fluff
layer and no bedload. c34 has 250 faces; its measured `Erosed_call` aggregate
is 0.66-0.78 s of a 4.7-6.2 s time loop (about 13%). Restart variants
`e02_f422_c34_erosilt` and `e02_f422_c65_erosilt_unstruc` cover restart.
Both meshes are small and cache-resident, so also derive a refined-mesh variant
of c34 (same physics, duration, output and timestep policy) whose sediment time
is several seconds.

**What Partheniades-Krone actually consumes.** In the [PK branch][pk] of
`erosilt`, per cell and fraction: `taub` (via `RP_TAUB`), `rhosol`, settling
velocity `ws`, bottom-layer thickness from `h1`, `fixfac`, `srcmax`, `frac`,
`tcrero_bed`/`eropar_bed`, transport parameters `par` (`tcrsed`, multipliers,
`powern`), and `maxslope` **only** when `wetslope` is active. In 2D, `taub` is
the cell gather of flow's `taubxu` in the [roughness loop][roughness]. After the
loop, `sourse`/`sinkse`, `kmxsed`, and the mud-fraction update are still needed.

**Candidate work that PK does not need**, for this case configuration
(verify every row before skipping; some feed output or `fm_bott3d`):

| Work in `fm_erosed` | Needed for PK-only? |
| --- | --- |
| `z0curk`/`z0rouk` link roughness (`get_chezy`, `exp`) | No, unless `bsskin` or output needs it; keep only the `taub` gather |
| `setucxqucyq_mor` and `uuu`/`vvv`/`umod`/`zumod` | No for the formula; check `bsskin`, map/his output and `fm_bott3d` |
| `compdiam`, `dxx`/`dg`/`dgsd`, `sandfrac`, `comphidexp` | No for one mud fraction; check output |
| Centre/link slopes (`dzdx`, `dzdy`, `e_dzdn`) | Only when `wetslope` is active |
| Per-cell Chezy, `ustarc`, `utot`, `taks0`, salinity/temperature | No |
| Filling ~40 `dll_reals` per cell; per-fraction `localpar` copy | Only `RP_TAUB`/`RP_RHOSL`/`RP_MUDFR` and the PK `par` entries |
| Bedload resets, edge transports, `upwbed` preparation | No (no bedload fraction) |

**Method.**

1. On a throwaway experiment branch, add a guarded fast path at the start of
   `fm_erosed`. The guard holds only if all fractions are mud with `iform = -3`
   and there are no waves, `bsskin`, fluff layer, user/DLL routine, 3D,
   spatially varying transport parameters, or sediment output that reads skipped
   arrays. The path performs the existing resets, the `taub` gather, the
   `erosilt` loop with the same arguments, and the required postprocessing.
   Leave everything else untouched and fall back to the generic path otherwise.
2. Correctness: c34, c65 and the two restart cases must pass TestBench. They
   should also be bitwise identical to the generic path at unchanged output
   precision, because the same arithmetic is executed for every consumed value.
   Any difference means the guard or the "not needed" table is wrong.
3. Timing: use Step 4 of the acceptance protocol (warm-up, at least five
   interleaved pairs, one thread). Record exclusive `fm_erosed` time,
   `Erosed_call` aggregate, full time loop and peak RSS for:
   **(a)** the current generic path, **(b)** the PK fast path, and **(c)** an
   intrinsic floor that times only the `taub` gather plus `erosilt` loop.
4. Answer question 1 with (a) vs (b). Answer question 2 with (b) and (c):
   (b) is what a PK-only `fm_erosed` would cost, and (b)-(c) is the remaining
   dispatch/reset overhead. Report the whole-run effect as well. With c34's
   ~13% sediment share, even removing all of `fm_erosed` bounds the time-loop
   gain at about 13%, and `fm_bott3d`'s share of `Erosed_call` is unaffected.

**Gate/decision.** The outcome steers Steps 2-6; this experiment is not merged
as-is. If (b) is much faster than (a), prefer generic per-predicate skipping
(Step 5) that reproduces most of that gain for every formula. Consider a
dedicated cohesive path only if generic skipping cannot get close to (b) and the
whole-run gain is material on representative mud models. Do not restrict
`fm_erosed` to one transport relation: the measured gain applies only to
PK-only models and would drop supported functionality for all others.

**Initial results (question 1, (a) vs (b)).** The experiment was measured on
top of merge `39e4213712`. The fast path is enabled by the environment variable
`DFM_EROSED_PK_ONLY=1` and guarded by: `kmx == 0`, no waves, no `bsskin`, no fluff
layer, no dune avalanching or bermslope transport, `uuuvvv`/`umod`/`zumod`/`dzduuvv`
output disabled, and every fraction non-bedload with `iform = -3`.

What the fast path skips:

- the `z0curk` link-roughness loop; it gathers `taub` only;
- `uuu`/`vvv`/`umod`/`zumod` and their dry/shallow-cell zeroing;
- `dzdx`/`dzdy`/`e_dzdt`; `e_dzdn` is kept for `maxslope`;
- the per-cell Chezy/`ustarc`/`utot`/`taks0` block and the `dll_reals` fill (only `RP_TAUB` is set);
- `fm_upwbed`.

Kept: `setucxqucyq_mor` (`hs_mor`/`ucxq_mor` feed `fm_bott3d`), the `uau` loop, and all resets and postprocessing.

- Build: `cmake --build build_fm-suite_release --target dflowfm-cli dflowfm_dll`,
  then `cmake --install build_fm-suite_release`. `bin/dflowfm` links the
  kernel statically, so rebuilding only `dflowfm_dll` does not change the CLI.
- Correctness: generic vs PK map and his files are bitwise identical for c34 and
  c65 (128 variables each, values and masks).
- Timing: Release, one thread, one warm-up, 7 interleaved pairs per case;
  `fm_erosed only` (`handle_extra(90)`), median [range]:

| Case | (a) generic [s] | (b) PK path [s] | Paired reduction |
| --- | --- | --- | --- |
| c34 (250 faces) | 0.392 [0.330-0.435] | 0.180 [0.167-0.214] | 54% [36-59%] |
| c65 (unstructured) | 0.679 [0.618-0.791] | 0.325 [0.308-0.344] | 51% [48-60%] |

  So for a PK-only model, roughly half of the exclusive `fm_erosed` time is spent
  on work that the formulation does not consume. The whole time loop is noisy on
  this shared host. Changes in its total time should not be read from these runs.
- At this stage, the core-floor measurement and remaining validation gates
  were still open; see the follow-up below for the floor measurement.

**Floor and further speedup (2026-12-15).** The follow-up experiment retains
the unchanged `erosilt` implementation, but adds a compact 2D caller. It
hoists fraction-invariant work, restores only transport parameters 11:18
(`erosilt` overwrites `par`), and removes the generic per-cell parameter-file
scan, DLL string/integer setup, unused DLL real entries and 3D preparation.
Besides the original PK guard, this caller requires constant transport
parameters, at least 18 parameter entries and disabled `sedpar` output.
It still evaluates the wet-cell mask and maximum adjacent bed slope and uses
the same depth, settling velocity, erosion limiter and bed properties as the
generic caller. All setup, resets, velocity reconstruction and postprocessing
outside the flux loop remain in place.

Experimental `DFM_EROSED_PK_ONLY` modes:

| Value | Mode |
| --- | --- |
| unset / `0` | Generic |
| `1` | Original PK preparation-skipping path |
| `2` | Compact PK caller as well |
| `3` | Compact PK plus 16 core replays per timestep, for floor measurement only |

With `WriteDetailedTimers = 1`, coarse timers split setup, shear gather,
bed preparation, flux loop and postprocessing. These timers noticeably
increase the cost of these small cases, so they are **disabled in the normal
timing comparisons below**, and enabled only for profiling and replay runs.
Mode 3 also times `PK floor replay x16`: on every timestep, after the normal
flux loop but before source/sink limiting, zero and re-gather `taub`, then
recompute the compact flux loop 16 times on the unchanged instantaneous state.
Divide that timer's accumulated wall time by 16. Replaying into the source/sink
arrays is idempotent here; the subsequent limiting/postprocessing runs only
once. This amortizes timer overhead without putting timers around individual
cell calls.

Fresh Release measurements, one thread, one warm-up per mode, seven
interleaved triplets per case (order `0,1,2` alternating with `2,1,0`):

| Case | Generic [s] | Original PK [s] | Compact PK [s] | Further paired reduction, PK to compact |
| --- | --- | --- | --- | --- |
| c34 | 0.406 [0.389-0.438] | 0.198 [0.190-0.207] | 0.143 [0.139-0.146] | 28% [24-31%] |
| c65 | 0.861 [0.771-0.998] | 0.437 [0.388-0.571] | 0.306 [0.291-0.418] | 26% [8-33%] |

Times are median [min-max] exclusive `fm_erosed only` totals for the full
simulation. The compact path reduces that total by a median paired **65% on
c34 and 62% on c65 relative to generic**. Paired percentage medians need not
equal the percentage calculated from two independent time medians.

Five replay runs per case, after a replay warm-up:

| Case | Empirical core floor [s], median [min-max] |
| --- | --- |
| c34 | 0.0756 [0.0745-0.0776] |
| c65 | 0.1965 [0.1881-0.2333] |

This is a **hot-cache core-cost estimate, not an achievable whole-routine
runtime or a mathematical lower bound**. It includes the shear gather, wet-cell
checks, adjacent-slope scan, minimal parameter restoration and unchanged
`erosilt` calls. It excludes array resets, velocity reconstruction, bed-property
and erosion-limiter updates, edge-slope preparation and postprocessing, some of
which are necessary for the coupled model. Do not compare the inflated
mode-3 `fm_erosed only` total with normal runs: it includes all 16 replays.
Shared-host contention remains visible, particularly for c65; the floor runs
are separate from the interleaved triplets.

**Validation and reproduction.**

- `cmake --build build_fm-suite_release --target dflowfm-cli dflowfm_dll --parallel 8`
  and `cmake --install build_fm-suite_release`: passed.
- All seven original-PK and seven compact-PK output pairs per case, and all
  five floor-replay runs per case, were compared with generic output:
  **38 comparisons passed**, each covering both NetCDF files and all 128
  variables. Comparison uses stored dtype, shape and raw bytes, with automatic
  mask/scale conversion disabled, including fill values and signed zeros;
  volatile global attributes are not compared.
- After hoisting the transport-array capacity checks to the compact-mode guard,
  the final build and install passed again; four additional compact/replay
  smoke comparisons (both cases) also passed bitwise. `git diff --check` passed.
- Session scripts `pk_floor_bench.sh` and `pk_compare.py`, together with the
  complete run log `pk-floor-runs.log`, are retained under
  `/home/dev/.copilot/session-state/f9a18999-ae11-4907-8e73-0b484290ec5a/files`.
  The runner copies input, sets `OMP_NUM_THREADS`, `MKL_NUM_THREADS` and
  `OPENBLAS_NUM_THREADS` to 1, then invokes
  `build_fm-suite_release/install/bin/dflowfm --autostartstop <mdu> -t 1`.
  Its invocation and comparison commands are:

  ```sh
  S=/home/dev/.copilot/session-state/f9a18999-ae11-4907-8e73-0b484290ec5a/files
  C=test/deltares_testbench/data/cases/e02_dflowfm/f022_morphology_2D
  # Example baseline and compact runs (0/1/2 for normal runs; 3 for replay):
  bash "$S/pk_floor_bench.sh" "$C/c34_erosilt/input" /tmp/pk-floor-repeat/c34 0 r1
  bash "$S/pk_floor_bench.sh" "$C/c34_erosilt/input" /tmp/pk-floor-repeat/c34 2 r1
  test/deltares_testbench/.venv/bin/python "$S/pk_compare.py" \
      /tmp/pk-floor-repeat/c34/mode0/r1 /tmp/pk-floor-repeat/c34/mode2/r1
  ```

**Conclusion.** Yes: simplifying the caller saves another 26-28% of the
remaining `fm_erosed` time without changing the formula or the tested output.
There is a gap to the empirical core floor, but eliminating that gap would
require proving which remaining resets, reconstructions and bed updates can be
skipped or shared; it is not all dispatch overhead. Prefer generalizing the
proven checks rather than restricting supported sediment relations. The
experiment remains opt-in and is not intended for merge as-is. Refined-mesh, peak-RSS, full TestBench
reference and restart checks remain outstanding.

### [~] Step 0 - Obtain trustworthy exclusive timings

**Prerequisite:** none. **Deliverable:** reproducible benchmark records.

1. Rebuild a known revision with the normal
   [build workflow](compiling_Linux.md) (`--keep-build`); fingerprint binaries.
   Preserve actual target optimization/OpenMP flags.
2. Keep the historical aggregate timer for compatibility. Add a distinct timer
   around only `fm_erosed` and a separate one for the block in `fm_bott3d`.
   Count actual calls and active cell/fraction evaluations.
3. Use a profiler, or a few opt-in coarse timers, to separate scratch/reset,
   velocity/roughness, bed properties/statistics/slopes, parameter preparation,
   formula execution, and edge/source postprocessing. Avoid per-cell timers.
   Record instrumentation overhead against an uninstrumented run.
4. Record allocation counts/bytes and peak RSS where tools permit. No `perf`,
   VTune or Valgrind executable was available during this investigation.
5. Add a larger benchmark input variant derived from an existing simple
   bedload case; keep physics, duration, output frequency and timestep policy
   identical between old/new executables. Make the timed region several seconds
   and include a mesh working set exceeding cache. Verify its transport and bed
   evolution, not only successful execution.

**Gate:** exclusive times explain where time goes; paired runs are stable enough
to rank work. No speed claim from the shared timer or a debug build.

**Progress:** an exclusive `fm_erosed` timer was added as `handle_extra(90)`;
the historical aggregate `Erosed_call` timer remains unchanged. Five paired
baseline/candidate runs now show lower exclusive time on both selected cases
and lower full time-loop time at the median. See the benchmark results below.
No call/evaluation counts, allocation profile, peak RSS or large-mesh fixture
has yet been collected, so Step 0 remains partial.

**Temporary coarse phase profile:** a one-run instrumented build was exercised
on c07 and c400; all 15 configured TestBench checks passed. The added timers
were removed after profiling, and the normal library was rebuilt. The cell and
fraction loop dominates both cases; the link roughness gather is only about 5%
of c400's exclusive time, so optimizing it alone is unlikely to meet the 10%
target.

| Case | `fm_erosed` only (s) | Setup/velocity (s) | Shared bed prep (s) | Cell/fraction loop (s) | Postprocess (s) | Roughness gather (s) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| c07 mixed transport | 2.844 | 0.091 | 0.307 | 2.084 | 0.169 | not separately timed |
| c400 bedload-only | 8.177 | 0.188 | 2.694 | 4.605 | 0.402 | 0.425 |

These are coarse, single-run instrumented timings, not before/after evidence;
phase sums do not fully account for the exclusive timer. A subsequent single
uninstrumented run measured 2.298 s on c07 and 7.982 s on c400, but was not
interleaved and cannot quantify instrumentation overhead or host variation.
Detailed cell/fraction subphase timing, call counts, allocations/RSS and the
large-mesh fixture are still outstanding.

**Fine-grained sampled profile (inconclusive):** a temporary run sampled every
tenth active `fm_erosed` call and every tenth cell. It reported parameter/formula
timers of 0.046/0.061 s on c07 and 0.319/0.345 s on c400, with all 15 configured
TestBench checks passing. These numbers are not valid estimates of the work: the
`Timers::timstrt` implementation calls `system_clock` and then `date_and_time`
before establishing its wall-clock start, so the latter call is included in
each timed interval; `timstop` also performs work before taking its stop clock.
Repeated per-fraction timer calls therefore contaminate the tiny sampled regions.
Do not extrapolate or use these values to rank parameter preparation versus
formula execution. The instrumentation has been removed. Finer profiling needs
a lower-overhead sampling method or batched timing windows.

The normal sources were rebuilt with
`cmake --build build_fm-suite_release --target dflowfm_dll test_dflowfm_kernel_gtest --parallel 4`;
the build passed. Focused validation with
`ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_fm_erosed'`
passed both tests. TestBench was not rerun after removing the temporary
instrumentation; the latest instrumented TestBench run had passed all 15
configured checks. The temporary sampled-profile install was removed.

### [~] Step 1 - Characterize missing branch/lifetime behavior

**Prerequisite:** Step 0 for final performance fixture choice.
**Deliverable:** focused regression tests, before production changes.

Existing black-box cases cover the seven paths measured above, but their configured
checks do not prove scratch reuse, absence of stale values, correct formula
capability decisions, or internal intermediate arrays. No direct `fm_erosed`
characterization test was found in the inspected kernel test sources.

Add a small initialized model fixture in the existing
[kernel test target][kernel-tests], rather than assembling hundreds of unrelated
module pointers manually. Capture legacy results before refactoring. Extend
[morphology tests][morph-tests] for parameter/formula-specific behavior.
Register new test sources in `add_fortran_gtest(SOURCES ...)` and mark no-argument
`bind(C)` test subroutines with `!$gtest`, following the
[Fortran test wrapper](../src/tools_gpl/gtest_fortran_wrapper/README.md).

| Test to add or extend | Regression it must detect |
| --- | --- |
| Two or more calls: wet -> shallow -> dry -> rewet; exercise depth thresholds | Stale sources, diffusion, centres/edges or asymmetry after skipped branches |
| Initialize/run/finalize two models of different mesh, layer and fraction sizes in one process | Retained workspace/cache with wrong shape, old data or missing cleanup; include zero suspended fractions |
| 3D column with `ndkx > ndx`, plus varying bottom/top layers | Incorrect scratch extent or vertical indexing after eliminating reallocation |
| Formula `4`, graded fractions and nonzero slope/availability effects; raw transport and parameter output enabled | Incorrectly discarded grain/slopes/output; mutated `par` reused as input |
| Constant, spatial and time-varying transport parameters, two fractions and two times | Cache freezes/contaminates inputs or ignores overrides; compare against legacy getter/results |
| Maximum-water-depth on/off and pure-1D branch of velocity preparation | Removed helper work changes effective depth, boundary behaviour or reconstructed velocities |
| Mixed sand/mud with active interaction, and fluff where affected | Treating all fractions like the first; skipping erosion-velocity/source work |
| Wave/non-wave configuration reload; known and user-defined formula payload where gating is introduced | Requirements cached across models; omitted plugin inputs; stale disabled outputs |

For each step implement only its prerequisite tests, not the entire matrix
speculatively. Compare internal arrays (`sourse`, `sour_im`, `sinkse`, `seddif`,
`rca`, `rsedeq`, `taurat`, `ust2`, centre and edge transports) as well as saved
outputs. Retain the existing reduction -> upwind -> slope/availability -> bed
update ordering and verify sediment mass balance/shortage accounting.

The user's local `sediment_high` cases are not registered TestBench cases;
preserve them untouched. If used as a new fixture, first make a small registered,
reproducible test with quantitative transport/bed/mass checks and managed input
and references. Do not rely on an untracked memo or plots as regression coverage.

**Gate:** tests distinguish the targeted wrong behaviour and pass on the
characterized baseline. Numerical changes need explicit investigation, not
silently regenerated reference files.

**Progress:** a focused initialized sediment-model test now calls `fm_erosed`
repeatedly, resets the model, initializes a larger mesh, and calls the routine
again. It caught an unrelated-but-coupled reset omission: the external-forcing
scratch array `grainlayerthickness` remained allocated, causing the next
initialization to fail with allocation status 151. The existing external-forcing
reset now deallocates it. A second fixture covers mixed bedload/mud on a sloping
mesh and checks positive mud erosion in every cell while all mud transport
parameters are constant. It then overrides `TcrEro` with alternating spatial
field values and verifies that low values permit erosion while high values
suppress it, then advances model time to verify a time-varying `TcrEro` table
changes erosion as expected. The workspace lifecycle test also changes from one
to two fractions while increasing mesh size. The tests do not yet cover the
broader matrix above, intermediate-array values, or unequal active 3D layer
counts.

A third fixture initializes a three-layer sigma model, confirms `ndkx > ndx`,
checks that packed `kbot`/`ktop` bounds vary across columns and fit within
`ndkx`, then runs `fm_fallve` and `fm_erosed` with different water depths by
cell. It checks finite sand source values and positive mud erosion in each cell.
The focused `test_fm_erosed` CTest selector now passes all three tests. This
covers the 3D scratch extent and varying packed offsets, but does not yet
exercise columns with different active layer counts or compare internal arrays
against legacy values.

### [~] Step 2 - Reuse and correctly size scratch

**Prerequisite:** Steps 0/1 lifetime and 3D tests.

- Choose the narrow FM model-owned workspace and connect its init/reset/cleanup
  to the existing model lifecycle; do not change shared morphology public APIs.
- Allocate velocity scratch to the actual required extents, preserve bounds,
  and resize only when mesh/layers/fractions/parameter count change.
- Allocate `area`, `deltas` and interaction scratch only in applicable paths.
- Preserve accumulator resets on reuse; persistent allocation does not imply
  persistent values are valid.
- Fix coupled allocation-status/error checks.

**Gate:** no steady-state heap allocation for these scratch arrays at fixed
dimensions, unchanged results, stable RSS across repeated initialization, and
measured allocation/time improvement. Retained memory should be reported, not
mistaken for a leak or ignored.

**Progress:** the FM-owned workspace now retains the former `fm_erosed` scratch
arrays, sizes velocity buffers to flow extents (`lnkx`/`ndkx`), resizes when
dimensions change, and is released on flow and full-model reset. Allocation
failure is checked before use. Heap-allocation counts, repeated-model RSS, and
steady-state allocation behavior have not been measured; optional-path
allocation has not been optimized. The new two-model test validates workspace
reuse and resizing for both mesh and fraction-count growth, and exposed/fixed
the `grainlayerthickness` reset leak described in Step 1.

### [~] Step 3 - Optimize parameter preparation

**Prerequisite:** Steps 0/1 parameter and output tests. Can be developed separately
from Step 2 after the baseline is stable.

- Add a constant/common path without per-parameter generic dispatch at every
  cell; preserve the existing getter for spatial/time/unknown cases initially.
- Copy pristine parameter bases to writable evaluation scratch; never feed
  diagnostic formula outputs back into the base.
- Hoist truly invariant payload fields/checks; keep changing time, density,
  spatial grain size, fraction and model-dependent fields current.

**Gate:** equivalent constant/spatial/time/plugin/output behaviour; reduced
parameter-call count and measured time. Keep public shared interfaces unchanged
on this FM branch; coordinate any necessary shared API work separately.

**Progress:** fractions whose transport parameters are all non-spatial now copy
the configured parameter vector directly instead of calling the generic
parameter getter. Spatial/time-dependent inputs retain the existing getter.
The mixed-fraction test exercises constant mud parameters across multiple cells
and checks that erosion remains positive in each, guarding against a mutated
formula output contaminating the next evaluation. It also sets a spatial field
for `TcrEro` and checks that different cell values produce the expected erosion
threshold behavior through the generic getter path. Time-varying parameter
behavior is also tested by reading a two-record `TcrEro` table and evaluating
`fm_erosed` at both times. Broader multi-fraction/time combinations,
plugin/output behavior, parameter-call counts and isolated timing remain
outstanding.

### [ ] Step 4 - Give small array kernels useful argument contracts

**Prerequisite:** Steps 0/1 reset/default tests; rerun Step 2 tests if combined.

- Extract only the measured reset or elementwise kernel(s).
- Prove actual allocations are disjoint and layout is suitable; use explicit
  sizes and non-pointer dummies with correct intent, not global alias assertions.
- Regenerate the optimization report with identical flags; inspect for SIMD or
  efficient bulk fill and absence of packing temporaries.
- Change traversal order only for independent standalone sweeps.

**Gate:** identical results including skipped regions; improved generated code
and runtime at representative sizes. Reject cosmetic extraction with no benefit.

### [~] Step 5 - Skip unneeded preparation, one predicate at a time

**Prerequisite:** Steps 0/1 relevant physics/output tests. Rebase on earlier work
before comparing cumulative results.

- Start with no-erosion maximum-slope scans, 2D-only scratch and no-wave-only
  local work if profiles show value.
- Add formula-specific preparation only after tracing every input and downstream
  consumer; keep the complete path for unknown/plugin formulas.
- Preserve shared output allocations/default values until every reader is
  audited. Treat slope/statistics/output gating as separate small patches.

**Gate:** both sides of each predicate are tested, including mixed fractions;
work/count/bytes are actually removed; no conservation or output regression.

**Progress:** the cell maximum-neighbour-slope scan is skipped when every
sediment fraction uses bedload. The workspace test exercises a single bedload
fraction; the mixed-fraction test verifies a mud fraction with a slope above the
wet-slope threshold produces positive erosion. No other formula-specific
preparation is gated, and scan counts/time saved have not been measured.

### [ ] Step 6 - Reduce remaining reconstruction/formula cost

**Prerequisite:** profile after Steps 2-5, plus relevant Step 1 tests.

- Evaluate link-once `get_chezy`/roughness followed by order-preserving gathers.
- Split depth preparation from velocity reconstruction only if it avoids
  substantial work while preserving 1D/3D/boundary semantics.
- Consider batching one common built-in formula across contiguous cells, without
  duplicating its physical relation. Separate interface overhead from formula
  math before deciding to specialize.
- Consider threading only after isolating mutable state and real reductions.

**Gate:** measured improvement exceeds extra scratch/traffic and complexity;
determinism/tolerances and MPI/ghost behaviour are retained.

## 4. Acceptance and continuation protocol

For every implementation step:

1. Build the smallest affected targets and run focused tests using the repository
   [unit-test workflow](unit-testing.md). Discover exact CTest names before using
   `ctest --test-dir <build> -R '<selected names>' --output-on-failure`.
2. Run the seven morphology-module TestBench cases above, plus affected
   restart, 1D, spatial-D50, hiding/exposure, mud/fluff and output cases. Extend
   selectors only for affected branches. Do not count legacy SedimentModelNr=2
   coverage as `fm_erosed` coverage.
3. Existing reference checks must pass. Also compare candidate vs a same-toolchain
   baseline at unchanged output precision; allocation/reset-only work should be
   bitwise equivalent where practical. Existing float-output tolerances alone
   are not sufficient for internal double-precision changes.
4. Benchmark uninstrumented binaries sequentially: warm-up, then at least five
   interleaved old/new pairs with identical inputs and thread settings. Preserve
   binaries/outputs separately. Record median, range, call/evaluation counts,
   exclusive routine time, aggregate sediment time, whole-loop/wall time and RSS.
5. As an initial go/no-go target, seek at least 10% exclusive-routine improvement
   on the targeted workload with no reproducible >3% whole-loop regression on
   other representative cases. These are **targets**, not observed results.
   If noise is comparable to the change, extend paired runs or obtain a quieter
   host; do not call it a win. Do not make wall-clock thresholds flaky CI tests.
6. Publish before/after compiler reports for pointer/layout changes. Keep normal
   compiler FP behaviour: no fast-math, relaxed accuracy or changed physics to
   manufacture a speedup.

Current implementation validation:

- `python build.py --config fm-suite --build-type Release --keep-build --build`
  completed successfully. The affected kernel and `dflowfm_dll` were rebuilt
  and installed so TestBench used the final shared runtime.
- From `test/deltares_testbench` with its `.venv` active and
  `OMP_NUM_THREADS=1 OMP_NUM_THREADS_SWAN=1 MKL_NUM_THREADS=1
  OPENBLAS_NUM_THREADS=1`:

  ```bash
  python TestBench.py --compare --config configs/dimr/dimr_dflowfm_lnx64.xml \
    --filter testcase=e02_f022_c02_trench_EH,e02_f022_c07_sedimentavailability,e02_f022_c33_graded_sediment_ConcBc,e02_f022_c34_erosilt,e02_f022_c400_hanneke_struiksma_coarse \
    --skip-download all
  ```

  Result: all 34 configured checks passed against the final relinked runtime.
  The final coupled-wave and 3D TestBench run passed all 12 checks (nine wave,
  three 3D); it was run before the final 2D rerun, against the same final
  relinked runtime.
- `ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_morphology\.'`
  passed all 4 morphology tests.
- Before the `fm_erosed` tests were moved out of the culvert test module,
  `ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_longculverts'`
  passed all 31 tests, including the workspace resize and mixed-fraction slope
  tests. These two sediment tests now live in `test_fm_erosed`; use the focused
  CTest selector below to run them without running the unrelated culvert tests.
- `ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_(longculverts|unstruc_model)\.'`
  passed all 39 selected model initialization and reset-lifecycle tests. These
  fixtures do not enable sediment and do not exercise `fm_erosed` workspace
  allocation or resizing; the dedicated sediment cases below were added later.
- `cmake --build build_fm-suite_release --target test_dflowfm_kernel_gtest --parallel 8`
  succeeded after moving the workspace and mixed-fraction sediment regressions
  into the dedicated `test_fm_erosed` module.
- `ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_fm_erosed'`
  passed both focused sediment tests.
- `ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_longculverts'`
  passed all 29 long-culvert tests; these do not exercise `fm_erosed`.
- `git diff --check` passed.

The final 2D run exercises morphology, cohesive sediment, graded fractions and
bedload-only transport. Together with the 3D and wave cases, these are
black-box regressions. The new focused tests cover workspace resizing across
mesh and fraction counts, constant mud parameters across cells, spatial and
time-varying `TcrEro` overrides, and the mixed-fraction slope-dependent erosion
path, and a three-layer 3D sigma model with varying packed bounds.
Intermediate-array equivalence and unequal active 3D layer counts remain
uncovered. The paired measurements below establish improvement for the two
selected workloads, but
do not establish general performance across larger meshes or other formulas.
Heap/allocation profiling, peak RSS, and a large-mesh benchmark remain
outstanding. Steps 0, 1, 2, 3, and 5 remain partial/open as indicated; Steps 4
and 6 have not started.

### Paired benchmark results and continuation

The candidate is commit `7611fd2f06` in this branch, built at
`/workspaces/Delft3D/build_fm-suite_release/install`. The baseline source is
revision `5b421ddca43716e876c6936504c0cc20ea9c0466` in the detached worktree
`/tmp/Delft3D-baseline`. Its only source modification is the same exclusive
`handle_extra(90)` timer around `fm_erosed`; the baseline and candidate Fortran
compiler flags were checked and match (`-O2 -assume recursion -qopenmp`).

The baseline was configured and built with:

```bash
cd /tmp/Delft3D-baseline
python build.py --config fm-suite --build-type Release --keep-build
cmake --build build_fm-suite_release --target dflowfm_dll --parallel 8
```

The target build succeeded and produced
`/tmp/Delft3D-baseline/build_fm-suite_release/dflowfm_lib/libdflowfm.so`.
`ldd` found no unresolved dependencies. A plain `cmake --install
build_fm-suite_release` was attempted but failed because the partial target build
does not contain unrelated `dimr_lib/libdimr.so`; it did not alter the
candidate installation. An isolated baseline runtime was made by copying the
candidate install to `/tmp/fm_erosed_benchmark/baseline_install` and replacing
only `lib/libdflowfm.so`. Loader traces confirmed that TestBench loaded the
baseline library for baseline runs and the candidate library for candidate
runs. Their SHA-256 hashes were, respectively,
`ad642c1098dcce45f7d5f6fb197bbddb9f56318d1bba0dc7e545dc5d9b0814cf` and
`01afd073bc12aba9d53492d3e1e8ae95980ebcdb01a3fd89c1c9e9f118bbb1e7`. The
shared TestBench engine symlink was not changed.

TestBench was run from `test/deltares_testbench` with its `.venv` active,
`--skip-download all`, one thread for OMP/MKL/OpenBLAS, and this runtime
override:

```text
--override-paths 'root[local]=<runtime-install>,from[local]=.'
```

The experiment used one warm-up per runtime/case, followed by five sequential
pairs, alternating baseline/candidate order (`AB`, `BA`, `AB`, `BA`, `AB`).
All configured TestBench checks passed on every measured run: seven checks for
the bedload-only case and eight for the mixed-transport case. The selected
workloads were:

- `e02_f022_c400_hanneke_struiksma_coarse` (bedload-only; target for the slope
  scan skip).
- `e02_f022_c07_sedimentavailability` (suspended plus bedload; covers the
  constant-parameter path without the all-bedload slope-scan predicate).

For each paired run, `fm_erosed only` and `total time in timeloop (h)` were
read from the diagnostic file; the latter was converted to seconds. The table
shows each variant's median and full range, plus the median and range of
per-pair reductions (`(baseline - candidate) / baseline`):

| Case | `fm_erosed` baseline s | `fm_erosed` candidate s | Paired reduction | Time-loop baseline s | Time-loop candidate s | Paired reduction |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| c400 bedload-only | 11.871 [11.058, 13.507] | 8.515 [7.717, 9.703] | 28.3% [24.8%, 32.2%] | 30.548 [28.026, 34.193] | 26.072 [23.722, 29.984] | 14.7% [10.9%, 16.7%] |
| c07 mixed transport | 2.626 [2.535, 2.839] | 2.196 [2.124, 2.416] | 16.7% [4.7%, 19.7%] | 10.259 [9.764, 11.470] | 9.591 [9.297, 10.651] | 6.9% [-3.8%, 9.1%] |

The median paired reduction in end-to-end TestBench process wall time was
10.7% on c400 and 4.5% on c07; it includes TestBench startup, file handling
and comparisons, so the timer and time-loop results are the primary measures.
One of five c07 pairs had a 3.8% time-loop regression; the other four improved
by 4.8%-9.1%, so no repeated >3% regression was observed. On c400, all five
paired time-loop reductions were 10.9%-16.7%. The candidate meets the initial
10% exclusive-time target on both cases and exceeds it for the c400 full
time-loop; these results apply only to these test cases.

For output equivalence, NetCDF outputs from the last candidate pair and a
baseline verification rerun were retained under
`/tmp/fm_erosed_benchmark/snapshots`. Baseline and candidate data were exactly
equal across 159 variables in three NetCDF files (maximum absolute difference
zero). The paired timing CSV and per-run TestBench logs are in
`/tmp/fm_erosed_benchmark/`. The one-minute host load during measured pairs
ranged from 1.02 to 1.24 on this shared host; no CPU affinity was set. Peak RSS
and allocation counts were not measured. c400 has only 240 saved mesh faces, so
a larger-mesh test is still needed before generalizing the result.

Step 0 remains partial: the exclusive timer and controlled paired comparisons
are complete, but allocation/peak-memory profiling, call/evaluation counts,
fine-grained cell/fraction profiling, and the large-mesh fixture remain open.
The temporary coarse profile identifies the cell/fraction loop as the dominant
measured phase; the roughness gather is a smaller opportunity. Step 1 is
partially advanced by workspace lifecycle, mesh/fraction resizing, and
mixed-fraction coverage. Spatial and time-varying `TcrEro` inputs are now
covered; 3D extents and internal-array/output equivalence remain open. Next, add
those characterization cases, then use low-overhead profiling to break down
the cell/fraction loop and prioritize work by measured cost.

### Conditional area allocation in `setucxqucyq_mor`

The candidate gates `area(ndx)` allocation and its zero-initialization loop on
`flow_solver == FLOW_SOLVER_FM .and. pure1d`. Every access to `area` remains
inside that branch. This removes one allocation/deallocation and one `ndx`
initialization scan per call on the FM 2D/3D and SRE paths; the pure-1D
calculation remains unchanged.

The change built and passed:

```bash
cmake --build build_fm-suite_release --target dflowfm_dll test_dflowfm_kernel_gtest --parallel 4
ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_fm_erosed'
git diff --check
```

The focused CTest selector passed all 3 tests. The pure-1D TestBench case
`e02_f037_c91_bifurcation_pure1d` passed its configured check with both runtime
variants; a direct comparison of `Flow1D_map.nc` found exact equality across
all 50 variables.

For performance, one unmeasured warm-up per runtime was followed by five
sequential, interleaved pairs for each case, with one thread for
OMP/MKL/OpenBLAS. The baseline runtime library hash was
`a0deb4b8921181bddf202c934cfa90150325d40f86f00c97e47929a39aa07881`; the
candidate hash was
`b03c5d870534b1c0d56c072f70771a9322635e8e546816abe0bea3766f5282ce`.
All 15 configured checks passed in each warm-up and each of the 10 measured
runs.

| Case | `fm_erosed` baseline median [range] s | Candidate median [range] s | Paired reduction median [range] | Time-loop baseline median [range] s | Candidate median [range] s | Paired reduction median [range] |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| c07 mixed transport | 2.715 [2.341, 5.018] | 2.331 [2.206, 3.391] | 14.2% [-1.2%, 53.8%] | 12.185 [10.250, 22.284] | 10.359 [9.900, 15.064] | 15.0% [-1.6%, 53.9%] |
| c400 bedload-only | 8.818 [8.217, 11.697] | 8.946 [8.245, 11.914] | -1.4% [-9.1%, 0.5%] | 26.875 [24.924, 35.921] | 27.288 [25.230, 36.641] | -1.5% [-8.8%, -0.1%] |

The two cases disagree: c07's paired median improves, but has a large timing
spread and one unusually slow baseline run; c400's `fm_erosed` time is slightly
slower in four of five pairs, with a small median regression relative to the
spread. Therefore the experiment does not establish a reliable general
speedup or satisfy the initial 10% target. Retain the low-risk elimination of
work that the non-pure-1D branches never use, but make no measured performance
claim. These small-mesh runs did not measure allocation counts or RSS. The
comparison logs and exact pure-1D output snapshots are in
`/tmp/fm_erosed_benchmark/area_allocation/`.

Next, obtain low-overhead allocation and cell/fraction profiling before
attempting another micro-optimization. In particular, determine whether
allocation churn is material relative to the already measured cell/fraction
loop; retain the larger-mesh and memory measurements as open Step 0 gates.

[allocation]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L265
[resets]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L356
[roughness]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L440
[grains]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L592
[slopes]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L638
[cells]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L690
[parameters]: ../src/utils_gpl/morphology/packages/morphology_data/src/morphology_data_module.f90#L2120
[tranb4]: ../src/utils_gpl/morphology/packages/morphology_kernel/src/tranb4.f90#L35
[pk]: ../src/utils_gpl/morphology/packages/morphology_kernel/src/erosilt.f90#L170
[velocities]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/setucxqucyq_mor.f90#L43
[velocity-allocation]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/flow_allocflow.f90#L639
[sedtra]: ../src/utils_gpl/morphology/packages/morphology_data/src/morphology_data_module.f90#L779
[caller]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute/step_reduce_transport_morpho.f90#L140
[bott3d]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/m_fm_bott3d.f90#L179
[flags]: ../build_fm-suite_release/dflowfm_kernel/CMakeFiles/dflowfm_kernel.dir/flags.make
[kernel-tests]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/test/CMakeLists.txt
[morph-tests]: ../src/utils_gpl/morphology/packages/morphology_kernel/test/test_morphology.f90
