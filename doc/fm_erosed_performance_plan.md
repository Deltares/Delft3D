# UNST-7863: speeding up `fm_erosed`

## Scope and hand-off

- Branch: `fm/bugfix/UNST-7863_fm_erosed_speed`.
- Investigation date: 2026-12-14.
- Source baseline: `5b421ddca43716e876c6936504c0cc20ea9c0466`.
- Deliverable: measurements, source/compiler evidence, staged implementation, and
  validation status. The implementation now includes selected Step 2, 3, and 5
  changes; their full acceptance gates remain open.
- The implementation proceeded before the proposed Step 1 characterization
  tests were added. Treat those tests and the remaining acceptance gates below
  as follow-up work, not as completed validation.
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
- [setucxqucyq_mor][velocities] allocates `area(ndx)` before deciding whether the
  pure-1D path requiring it is active.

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
No call/evaluation counts, allocation profile, peak RSS, phase breakdown, or
large-mesh fixture has yet been collected, so Step 0 remains partial.

### [ ] Step 1 - Characterize missing branch/lifetime behavior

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

**Progress:** no dedicated initialized-model characterization fixture was
added. Existing TestBench coverage passes for representative 2D, 3D, bedload-
only, cohesive, graded-fraction, and coupled-wave cases, but does not prove
workspace resize/reuse across differently sized models in one process or
intermediate-array behavior.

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
allocation has not been optimized.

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
No parameter-call counter or isolated timing has verified the expected benefit;
the full parameter/output characterization matrix remains outstanding.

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
sediment fraction uses bedload. No other formula-specific preparation is gated.
Representative TestBench checks pass, but there is no dedicated test for both
sides of this predicate or a measured count/time reduction.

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
- `ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_longculverts'`
  passed all 29 selected kernel tests.
- `ctest --test-dir build_fm-suite_release --output-on-failure -R '^test_(longculverts|unstruc_model)\.'`
  passed all 39 selected model initialization and reset-lifecycle tests. These
  fixtures do not enable sediment and do not exercise `fm_erosed` workspace
  allocation or resizing.
- `git diff --check` passed.

The final 2D run exercises morphology, cohesive sediment, graded fractions and
bedload-only transport. Together with the 3D and wave cases, these are
black-box regressions, not the missing focused workspace/parameter/predicate
characterization tests. The paired measurements below establish improvement
for the two selected workloads, but do not establish general performance across
larger meshes or other formulas. Heap/allocation profiling, peak RSS, and a
large-mesh benchmark remain outstanding. Steps 0, 1, 2, 3, and 5 remain
partial/open as indicated; Steps 4 and 6 have not started.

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
coarse phase profiling, and the large-mesh fixture remain open. The next
planned work is Step 1: add focused characterization coverage for workspace
reuse/resize and both sides of the constant-parameter and slope-scan predicates
before further optimization.

[allocation]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L265
[resets]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L356
[roughness]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L440
[grains]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L592
[slopes]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L638
[cells]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/fm_erosed.f90#L690
[parameters]: ../src/utils_gpl/morphology/packages/morphology_data/src/morphology_data_module.f90#L2120
[tranb4]: ../src/utils_gpl/morphology/packages/morphology_kernel/src/tranb4.f90#L35
[velocities]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/setucxqucyq_mor.f90#L43
[velocity-allocation]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/flow_allocflow.f90#L639
[sedtra]: ../src/utils_gpl/morphology/packages/morphology_data/src/morphology_data_module.f90#L779
[caller]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute/step_reduce_transport_morpho.f90#L140
[bott3d]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/m_fm_bott3d.f90#L179
[flags]: ../build_fm-suite_release/dflowfm_kernel/CMakeFiles/dflowfm_kernel.dir/flags.make
[kernel-tests]: ../src/engines_gpl/dflowfm/packages/dflowfm_kernel/test/CMakeLists.txt
[morph-tests]: ../src/utils_gpl/morphology/packages/morphology_kernel/test/test_morphology.f90
