# Plan: 1D morphological boundary-condition tests (UNST-10633)

Branch: `fm/bugfix/UNST-10633_1D_BC_mor` (created locally from `main` @ `5b421ddca4`, no commits, not pushed).
Status: **planning, awaiting review. No source or test files changed yet.** Base case c31 measured (section 10).

## 1. Problem

In the r003 case, `[Boundary] Name = us, IBedCond = 1` did not keep the upstream bed fixed. The upstream reach aggraded about 11 m. The bed arrays matched r002, which has no morphology boundary override. The `IBedCond = 1` default is "Depth prescribed: fixed" (`rdmor.f90`, ~line 130 and ~line 2003).

## 2. Findings so far

Verified by reading code:

- `m_fm_bott3d.f90` (`fm_apply_bed_boundary_condition`, ~lines 1486-1575). `case (1)` is "fixed bed level: no update". It leaves `blchg(nm)` untouched. `nm` is the interior cell next to the boundary. Cases 0/4/5 add the ghost-cell change. Any boundary whose flow points inward (`u1(lm) < 0`) is forced to `icond = 0`.
- `m_fm_bott3d.f90`, `fm_bott3d`, inside `if (bedupd)` (~line 1880-1910). `fm_update_crosssections(blchg)` is called **unconditionally** for every 1D node, and runs before the Neumann update for `icond == 0`. The Neumann update is the only icond-specific code after that call.
- `m_fm_update_crosssections.f90`, line 80 loops over `ndx2D+1 .. ndxi_mor` (all internal 1D nodes, which includes the boundary-adjacent `nm`). For tabulated cross-sections it:
  - converts `blchg(nm)` to a volume (line 110),
  - rewrites `cdef%height` (lines 111-160),
  - sets `blchg(nm) = height(1) - bedLevel` for single-section nodes (line 166).
  
  No `icond` check is made here. A fixed boundary therefore does not protect the boundary-adjacent 1D node from sediment deposited there.

Hypothesis (not yet reproduced): for `IBedCond = 1` the boundary-adjacent 1D node still receives the interior sediment budget and the cross-section update, so the bed rises. Whether this is the bug depends on the intended meaning of "fixed" (see open question Q1).

Other facts:
- Synthetic 2D reruns (`test/local_test/syn2d_base`, `syn2d_ibed`) show no effect over 1 day with MorFac=20. They are too short and too small to reproduce the aggradation. Scratch folder, untracked, not to be committed.
- With `SedimentModelNr = 4`, `BedlevType` must be 1 or the kernel stops.
- Legacy MDU keys: the first duplicate wins (`tree_struct.f90:452-466`).

## 3. Test locations

### 3a. Unit tests (Fortran gtest), recommended for the core behaviour
- New file: `src/engines_gpl/dflowfm/packages/dflowfm_kernel/test/src/test_bed_boundary_condition.f90`
- Register it in `src/engines_gpl/dflowfm/packages/dflowfm_kernel/test/CMakeLists.txt` under `add_fortran_gtest(test_dflowfm_kernel_gtest ... SOURCES ...)`.
- Convention: `!$gtest` markers on no-argument `bind(C)` subroutines (see `test_unstruc_model.f90`, `test_1d_grid.f90`).
- No existing unit test touches `morbnd`, `bedupd`, `fm_apply_bed_boundary_condition`, or `fm_update_crosssections` (checked by grep over `test/src`).
- Build dir available: `build_fm-suite_debug` (contains `test_dflowfm_kernel_gtest`).

### 3b. TestBench cases (end-to-end, 1D morphology)
- Existing 1D morphology cases are DVC-only and cannot run locally:
  - `e02_dflowfm/f500_implicit1d/c02_morpho`, `c03_morpho_junctions` (`dimr_dflowfm_all_but_validation_cases.xml`, ~lines 9776 and 9789). Check `mesh1d_mor_bl`.
  - `e02_dflowfm/f037_mor1d_tabulated_crosssections/*` (~lines 6995-7023).
- TestBench data is DVC-managed. A folder with plain files and no `.dvc` pointer is `HandlerType.NONE` (`src/utils/handlers/resolve_handler.py:33-36`), so new short cases need their input data pushed to the DVC remote. This needs your decision (Q2).
- Runtime budget per case: ≤ 3 min hard limit, target < 1 min. Use a short channel, few hours of simulation time, and a large MorFac.

## 4. Test matrix (behaviour that must hold)

For every open-boundary bed condition (`icond` 0-7 from the `select case` in `fm_apply_bed_boundary_condition`), for both inflow (`u1 < 0`) and outflow (`u1 > 0`), on a 1D tabulated-cross-section channel:

| # | Condition | Expected behaviour (to confirm, see Q1) | Unit | TestBench |
|---|-----------|-----------------------------------------|------|-----------|
| 1 | `IBedCond=1` fixed | Boundary-adjacent bed level unchanged after N morph steps, despite sediment transport | yes | yes (regression for r003) |
| 2 | `IBedCond=0` free / outflow | Neumann: bed at boundary equals bed of ghost-adjacent cell | yes | optional |
| 3 | `IBedCond=2` prescribed depth (`ibcmt(3)` 1 and 2) | Bed level equals prescribed level at the boundary | yes | optional |
| 4 | `IBedCond=3` prescribed depth change rate | Bed changes by `rate * dtmor` per step | yes | no |
| 5 | `IBedCond=4/5` prescribed transport | Transport enforced at boundary | yes | no |
| 6 | `IBedCond=6` prescribed bed level | Bed level equals prescribed level | yes | optional |
| 7 | `IBedCond=7` prescribed bed level change rate | `blchg(nm) += rate*alfa_mag*dtmor` per step | yes | no |
| 8 | Inflow flips to outflow (`u1` sign change) | Forced to `icond = 0` as documented | yes | no |
| 9 | `ICmpCond` fixed vs free composition at inflow | Composition unchanged at fixed boundary | yes | optional |

The unit tests should fail for case 1 before any kernel fix (the regression for r003). The other rows are guards: they must still pass after the fix.

## 5. TDD steps (checkboxes = status)

- [x] 0. Read `IBedCond` 7 and the rest of `fm_apply_bed_boundary_condition`. Results: case 7 = prescribed bed level change rate (`blchg(nm) += rate*alfa_mag*dtmor`, `m_fm_bott3d.f90` ~1581-1587). Case 6 = prescribed bed level (~1570-1577). Composition (`ICmpCond`) is not handled in this routine; locate it in a separate step before writing row 9.
- [ ] 1. Get review of this plan; answer Q1-Q3.
- [ ] 2. Add `test_bed_boundary_condition.f90` with the case-1 test (fixed boundary keeps bed). Register in `CMakeLists.txt`. Build and run it. **Confirm it fails for the right reason.**
- [ ] 3. Add guard tests for cases 2-6 and 8 (should pass before the fix).
- [ ] 4. Reproduce the bug with a short TestBench-sized case (decide DVC upload, Q2).
- [ ] 5. Smallest kernel fix in `m_fm_bott3d.f90` and/or `m_fm_update_crosssections.f90` that makes case-1 pass. No unrelated changes.
- [ ] 6. Rebuild and run: `test_dflowfm_kernel_gtest` with `--gtest_filter` on the new tests, then the full kernel gtest suite.
- [ ] 7. Run the new TestBench case(s), with the runtime recorded (must be < 3 min, target < 1 min).
- [ ] 8. Run `fprettify` check on changed Fortran files (repo tool in `.github/instructions/fortran.instructions.md`).
- [ ] 9. Remove `test/local_test/` (untracked scratch) before any commit. Commit with the Copilot co-author trailer.

## 6. Decisions (answered by user)

- **Q1. Meaning of "fixed" (`IBedCond = 1`):** option B. Only the boundary contribution is zero; the interior sediment budget still applies (current 2D code path). **Open follow-up:** under B, what exactly is wrong in r003 (see section 7).
- **Q2. TestBench data:** user can push new short case data to DVC. Add TestBench cases.
- **Q3. Remote:** push the branch to `origin`. No PR yet.

## 7. Clarified expectation (answered by user)

- A rise at the upstream boundary is allowed under option B, but the **11 m aggradation in r003 is unrealistic**. The bug is the magnitude and behaviour, not the existence of a rise.
- Tests must use **synthetic simple 1D models** where the effect is easy to see. Do not use r003.
- Tests must use the **generic solver**, not `implicit1d`.
- Candidate invariant for tests: sediment mass conservation. Sum of bed change times cell area over the 1D reach equals net sediment flux through the open boundaries. Also: the bed change at a fixed boundary equals the interior budget only (no extra boundary contribution), and the magnitude stays physically bounded for the simple case.
- The `implicit1d` blow-up (node 761, about 1e19 m) is out of scope for this test set.
- "Generic solver" means `FlowSolver = generic1d2d3d` in the MDU (as in `test/local_test/r001/sre2fm_case.mdu:24`).

## 8. Additional requirements (answered by user, latest)

- **New 1D morphology TestBench cases go in `e02_dflowfm/f037_mor1d_tabulated_crosssections`.** Inspect the existing models there first and reuse them where possible (copy a case, then shorten and adapt it). Do not create a new model from scratch unless no existing one fits.
- **Equilibrium-slope scenario (the main TDD test):**
  1. Initial condition: rectangular channel in equilibrium, i.e. normal flow.
  2. Upstream discharge is constant.
  3. Downstream water level is set so that normal flow holds for the given slope and friction coefficient.
  4. Downstream water level is then lowered.
  5. Expected behaviour: with a **fixed upstream morphological BC** (`IBedCond = 1`), the channel slope increases (bed erodes downstream and/or aggrades less upstream). This is the check to implement.
- **No r003 testing for now.**
- **DVC:** adding and pulling DVC data is authorised (credentials are available).

## 9. Commands (to verify when run)

- Kernel gtest binary: `build_fm-suite_debug/dflowfm_kernel/test/test_dflowfm_kernel_gtest`
- Rebuild target: via the `build-delft3d` skill (`build.py`) or `cmake --build build_fm-suite_debug --target test_dflowfm_kernel_gtest`
- TestBench: via the `run-testbench` skill, after `install-testbench` if needed.
- Scratch run (release build, untracked copy in `test/local_test/c31_run/`): `build_fm-suite_release/dflowfm_cli_exe/dflowfm --nodisplay --autostartstop c31.mdu`, exit 0, about 21 s wall clock for the full 120-day run.
- DVC: `test/deltares_testbench/.venv/bin/dvc pull <case>/input.dvc` (the `dvc` binary is not on PATH).

## 10. f037 base-case findings (c31, measured)

Base model: `e02_dflowfm/f037_mor1d_tabulated_crosssections/c31_shoal_ds_IBedCond0_us_IBedCond1/input` (`c31.mdu`, `c31.mor`, `c31.sed`, `c31.bc`).

- Geometry: 10 km single branch, 40 edges (250 m), 41 nodes. Effective rectangular cross section: 200 m wide, zwRiver levels 0-5 m.
- Friction: Chezy `UnifFrictCoef = 50`.
- Bed (from the t=0 map, `mesh1d_flowelem_bl`): 1.0 m at upstream node 1, falling linearly to 0.0 m at node 41. Slope S ≈ 1e-4. The bed is **not flat**; the earlier "thalweg = 0" concern is resolved by this result. (Node ordering is not strictly monotonic in the mesh arrays: nodes 18-22 appear out of sequence.)
- Boundaries: discharge 1000 m³/s at upstream node 1 (`IBedCond = 1`, fixed). Water level 4.6275 m at downstream node 41 (`IBedCond = 0`, free). Initial WL 3.0 m.
- Time: `Tunit = M`, so `TStop = 172800` is **120 days**, not 2 days. Wall clock 21 s, which is too long for a test. The test will need a shorter TStop and/or a larger MorFac.
- Hydraulics (map at t = 1 day): WL 5.71 m upstream, 4.65 m downstream. Surface drop ≈ 1.05 m over 10 km (S ≈ 1e-4), so near-uniform flow at depth ≈ 4.65 m. This matches the normal-depth estimate (≈ 4.64 m for C = 50, Q = 1000, B = 200).
- Morphology (not in equilibrium): over 120 days node 20 bed drops 0.90 → 0.49 m, and downstream node 41 aggrades 0 → 0.036 m. Node 1 stays at 1.0 m (fixed, as expected). So with this slope and transport relation the bed is still adjusting; the **initial state is not a morphological equilibrium**.

Design consequences for the equilibrium test (section 8):
- Start from uniform flow at depth ≈ 4.64 m, S ≈ 1e-4, with the bed as-is.
- Option A: use a short run (days) and compare the bed slope before and after lowering the downstream WL. Under a fixed upstream BC, the slope should increase.
- Option B: first find (offline or in a pre-run) a bed in equilibrium with the transport, then apply the lowered WL. This needs a separate calibration step.
- Lowering the downstream WL needs a time series in the external forcing (a step from 4.6275 to a lower value at a chosen time). This is the only new forcing item.

Open design questions for review: option A or B; the size of the WL drop; MorFac and run length (target < 1 min).

**Superseded by section 11** (user chose a uniform-slope initial state and a continuous WL drop; option A/B and the WL drop size are answered).

## 11. Agreed design (user answers) and pilot results

User decisions:
- **Equilibrium from the start:** the bed is linear with constant slope S = 1e-4 over the whole domain (no shoal). Initial flow is normal flow for S, C = 50, Q = 1000 m³/s, B = 200 m. Normal depth using the hydraulic radius is **h_n = 4.713 m**, solved numerically. The wide-channel approximation (4.64 m) is less accurate.
- **Downstream forcing:** continuous lowering over the whole simulation, about 20% of the initial depth. Chosen: WL linear from 4.713 m to **3.77 m** (drop 0.943 m) over 120 days.
- **Run length:** long enough for the downstream change to be felt upstream. The bed response reaches node 10 (2.5 km from the outlet) within 20 days, so the run length is driven by that.

Pilot 1 (scratch, `test/local_test/pilot_uniform/`): uniform-slope bed, constant WL 4.713 m, 120 days, MorFac = 1.
- Interior bed drift at node 20: 0.4999 → 0.5040 m over 120 days (about 4 mm). Equilibrium holds to a good approximation.
- WL profile steady (upstream 5.73 m, downstream 4.74 m).

Pilot 2 (scratch, same folder): WL ramp 4.713 → 3.77 m over 120 days, MorFac = 1.

| time | bed n1 (fixed) | bed n10 | bed n20 | bed n30 | bed n41 | slope (n1 → n41) |
|---|---|---|---|---|---|---|
| 0 d | 1.0000 | 0.7500 | 0.5000 | 0.2500 | 0.0000 | 1.00e-4 |
| 20 d | 0.9998 | 0.7478 | 0.4974 | 0.2468 | -0.0037 | 1.04e-4 |
| 60 d | 0.9998 | 0.7251 | 0.4670 | 0.2091 | -0.0512 | 1.10e-4 |
| 120 d | 0.9998 | 0.6722 | 0.3637 | 0.0646 | -0.2378 | 1.24e-4 |

- The slope increases and the response reaches the upstream half, as the user expects.
- The upstream fixed bed drifts by 0.0002 m. Proposed tolerance for the test: |Δz(node 1)| < 1e-3 m.
- Wall clock: about 21 s for 120 days with MorFac = 1 (only MorFac 1 was timed at this stage; see section 14 for MorFac 10).

**Important TDD implication:** pilot 2 shows the slope increasing with a fixed upstream bed, and no upstream aggradation (only -0.0002 m at node 1). So the slope test **probably passes on the current kernel**. The r003 bug (11 m upstream rise) is not reproduced by this scenario. Before writing a test that must fail, we need either:
- a scenario that triggers the bug (e.g., r003 conditions in a short model: check which settings differ, such as `ICmpCond`, sediment model, MorStt, or the inflow sign flip), or
- an agreed definition of the bug that the test can check, such as the upstream boundary bed change must be zero (currently 2e-4 m, not 0).

New TestBench case to be created from c31 in `f037_mor1d_tabulated_crosssections`:
- Name and folder: to be chosen (free `c` number in f037).
- Changes from c31: bed levels of the five shoal sections in `c31_CrossSectionDefinitions.ini` (chainages 4250-5250 m) made linear; WL forcing as a ramp in `c31.bc`; `WaterLevIni` kept at 3 m (spin-up within MorStt, 12 h).
- Pilot scratch folder: `test/local_test/pilot_uniform/` (untracked, not to be committed).

Remaining review items:
- Q-A: which scenario reproduces the bug (the uniform-slope test may pass on the current code).
- Q-B: MorFac and run length (current: MorFac 1, 120 days, about 21 s).
- Q-C: which new TestBench case name to use in f037.

## 12. One-year pilot run (user request: "run this simulation for longer")

Setup (scratch `test/local_test/pilot_uniform/`): as pilot 2, but `TStop` = 525600 min (365 days). The WL timeseries in `c31.bc` was extended with a point `525600 3.77`. Without it the run stopped at 120 days ("Error while updating boundary forcing"). Wall clock: 69 s (MorFac = 1). That is over the 1-minute target, so the final test needs a shorter run (about 35 s for 180 days) or a larger MorFac.

| day | bed n1 (fixed) | bed n10 | bed n20 | bed n30 | bed n41 | s1 n1 | s1 n41 | slope ×1e4 |
|---|---|---|---|---|---|---|---|---|
| 0 | 1.0000 | 0.7750 | 0.5250 | 0.2750 | 0.0000 | 3.00 | 3.00 | 1.00 |
| 30 | 0.9998 | 0.7694 | 0.5182 | 0.2668 | -0.0100 | 5.60 | 4.50 | 1.10 |
| 120 | 0.9998 | 0.7040 | 0.3939 | 0.0944 | -0.2378 | 5.25 | 3.81 | 1.44 |
| 180 | 0.9998 | 0.6866 | 0.3409 | 0.0006 | -0.3665 | 5.21 | 3.80 | 1.41 |
| 365 | 0.9998 | 0.6845 | 0.3342 | -0.0161 | -0.4013 | 5.21 | 3.80 | 1.40 |

Findings:
- The upstream fixed bed moves by 0.19 mm in a year (not 0 mm). The slope increases from 1.0e-4 to about 1.40e-4 and levels off after about 180 days. This is the expected behaviour in the user's brief.
- The bed at the downstream outlet erodes by 0.40 m. The bed changes stop after about 200 days.
- No upstream aggradation, even over one year. The r003 bug (11 m upstream rise) is **not** reproduced by this uniform-slope scenario, even though it uses the same `us IBedCond=1` setting as r003.
- Initial transient: the water surface starts at `WaterLevIni` = 3 m and jumps to about 5.6 m within 30 days.

Implication for TDD: a slope-increase test passes on the current kernel. A failing test needs a different trigger, such as the r003 settings that differ from this case (to be identified).

## 13. Upstream bed condition free (IBedCond = 0), one-year run

Scratch case `test/local_test/pilot_uniform_free/`: copy of pilot 2 with one-year `TStop` and extended WL series. Only change: `c31.mor`, node #1 (upstream) `IBedCond` 1 → 0 (bed level free). Wall clock 71 s.

| day | bed n1 (fixed) | bed n1 (free) | bed n20 (fixed) | bed n20 (free) | bed n41 (fixed) | bed n41 (free) | slope ×1e4 (fixed / free) |
|---|---|---|---|---|---|---|---|
| 30 | 0.9998 | 0.9990 | 0.5182 | 0.5182 | -0.0100 | -0.0100 | 1.10 / 1.10 |
| 120 | 0.9998 | 0.9944 | 0.3939 | 0.3925 | -0.2378 | -0.2378 | 1.44 / 1.44 |
| 365 | 0.9998 | 0.9760 | 0.3342 | 0.3192 | -0.4013 | -0.4091 | 1.40 / 1.39 |

- Fixed upstream: upstream bed changes by 0.19 mm in a year.
- Free upstream: upstream bed **erodes** by 24 mm in a year. Still no aggradation. The interior and outlet responses differ only slightly.
- Both behave physically: a fixed inflow bed holds, and a free inflow bed follows the local erosion.

Status: the r003 upstream aggradation (11 m) is still not reproduced in either setting. The uniform-slope case cannot serve as the failing test on its own.

## 14. 10-year runs with MorFac 10 (fixed and free upstream bed)

Setup: both scratch cases (`test/local_test/pilot_uniform/` fixed, `test/local_test/pilot_uniform_free/` free) with `TStop` = 5256000 min (3650 days), WL series extended to 3.77 m at that time, `MorFac` = 10. Morphological time = 10 × 3650 days ≈ 100 years. Wall clock: 71 min (free) and 89 min (fixed), both in parallel on 24 cores.

| hydro day | bed n1 fixed | bed n1 free | bed n20 fixed | bed n20 free | bed n41 fixed | bed n41 free | slope ×1e4 fixed / free |
|---|---|---|---|---|---|---|---|
| 30 | 0.9998 | 0.9900 | 0.4923 | 0.4871 | -0.0593 | -0.0611 | 1.09 / 1.09 |
| 365 | 0.9998 | 0.7776 | 0.3342 | 0.1655 | -0.4013 | -0.5131 | 1.40 / 1.30 |
| 1000 | 0.9998 | 0.4442 | 0.3342 | -0.0976 | -0.4013 | -0.6982 | 1.40 / 1.15 |
| 2000 | 0.9998 | 0.0749 | 0.3342 | -0.3965 | -0.4013 | -0.9188 | 1.40 / 1.00 |
| 3650 | 0.9998 | -0.3331 | 0.3342 | -0.7355 | -0.4013 | -1.1812 | 1.40 / 0.85 |

Findings:
- **Fixed upstream bed:** the profile is steady from about 1 year on. Between 1000 and 3650 days nothing changes. The slope settles at 1.40e-4. The upstream bed stays at 0.9998 m (drift 0.2 mm).
- **Free upstream bed:** the whole bed keeps eroding. Upstream erodes by 1.33 m and the outlet by 1.18 m over 10 years. The bed slope falls from 1.00e-4 to 0.85e-4 and is still changing at the end of the run. The water-level slope falls with it.
- The two cases agree for the first ~30 days (same spin-up response), then diverge once the upstream bed is free to move.
- The free result is consistent with a clear-water inflow (no sediment supply at the upstream boundary). The channel degrades until the slope flattens, which takes far longer than 10 years here. The user's conclusion that the boundary condition is applied correctly is recorded; the mass balance of the free case is not checked yet.

Test-length implication (TestBench target < 1 min, hard limit 3 min):
- Fixed-BC steady state is reached within about 30 hydro days at MorFac 10, so a short run is enough scientifically.
- Run time with MorFac 10 is **not** linear in hydro time. The 10-year MorFac 10 runs took 71-89 min. A linear extrapolation from the MorFac 1 timing (69 s per hydro year) would predict about 12 min, so the MorFac 10 cost is roughly 6× higher. A 60-day MorFac 10 test must be measured before it is accepted. A MorFac 1 test of about 60 days (≈ 12 s) is a safe fallback.
- The 10-year runs above are for exploration only (70-90 min); they are not test candidates.

## 15. Free upstream BC: source check (open)

Source (`m_fm_bott3d.f90`, `fm_update_bed_level`, ~1906-1915):
- The `icond == 0` (free) boundary copies the neighbour's final change, `blchg(nm) = blchg(nxmx)`, and its bed level, after the cross-section update. This is a zero-gradient (Neumann) condition, which matches the intended meaning of "free".
- The `icond` 4/5 transport-prescription path (`fm_bed_boundary_conditions`) is not used by these cases.

Output check (not conclusive):
- Comparing mesh-node bed levels (`mesh1d_mor_bl`) at node 1 and node 2 does not test the copy, because the kernel acts on flow cells, not mesh nodes.
- `mesh1d_flowelem_bl` is stored as a static field (shape 41, no time axis), so flow-cell bed change over time is not in the existing map output.

Next: verify the copy with flow-cell output (extra output variable or a short re-run), and check the sediment mass balance at the upstream boundary. Until then, the free-BC degradation is not confirmed as correct physics.

**Update (user decision):** the user accepted the free-BC behaviour as correct and asked to move on to the fixed upstream BC. The free-BC mass-balance check is therefore deferred, not a blocker.

## 16. Fixed upstream BC: 60-day timing run (scratch `test/local_test/pilot_test60/`)

- Setup: uniform-slope pilot (fixed upstream, MorFac 10, WL ramp 4.713 → 3.77 m), `TStop` 86400 min (60 days).
- Wall time: **73 s** (within the 3 min limit, just above the 1 min goal).
- Completed cleanly. The only "error" in the log is the benign line `mass error from ssc limitation`.
- Upstream bed (fixed): 0.9998 m throughout (no change, as expected).
- Outlet bed: 0.000 → -0.161 m at day 60. Slope 1.00e-4 → 1.16e-4 at day 60. The slope is still rising at day 60.

**Correction to section 14:** the earlier claim "fixed-BC steady state is reached within about 30 hydro days" is wrong. The slope is still increasing at day 60. The one-year run (section 12) settles only after about 180 days, and the 10-year run is steady from about 1 year on. A 60-day test shows the slope increase but not the steady state, so the test should check the direction and size of the change, not a steady-state value.

**Implication for TDD:** the fixed-upstream slope increase is present on the current kernel, so a test for it would pass before any fix. The r003 aggradation bug is still not reproduced by any schematic case. The failing test therefore still needs a defined trigger.

**Source check of the fixed BC (user request):**
- `fm_apply_bed_boundary_condition` case 1 (`m_fm_bott3d.f90` ~1538-1542) adds nothing to `blchg(nm)`, so the fixed cell gets no direct update.
- `fm_update_crosssections(blchg)` (`m_fm_update_crosssections.f90` line 80) loops over all internal 1D nodes `ndx2D+1 .. ndxi_mor` with no `icond` check. If `nm` (`ln(1,Lf)`, from `flow_sedmorinit.f90` 208-209) is internal, the fixed cell can still change through the cross-section update. This is a possible cause of the small (about 0.2 mm) drift at the fixed node. Not confirmed: the output is at mesh nodes, not at the flow cell, and the `ln(1,L)` / `ln(2,L)` convention for boundary links is not verified.
- For the free case (icond 0), lines 1912-1913 copy `bl` and `blchg` from `nxmx` (`ln(2,Lf)`) to `nm`. The erosion seen in the runs is consistent with `nxmx` being an internal cell.

Open: confirm the `ln` convention for boundary links, and check whether the fixed cell's flow-cell bed changes (needs flow-cell output).




## 17. Implicit1d repeat of the 60-day pilots (`FlowSolver = implicit1d`)

Scratch: `test/local_test/pilot_impl_fixed/` and `pilot_impl_free/` (copies of `pilot_test60` and `pilot_uniform_free`, `FlowSolver = implicit1d` in `[numerics]`, `TStop` 86400, MorFac 10). The `.dia` confirms `FlowSolver = implicit1d`. Both runs exit 0 in about 14 s (generic fixed: 73 s).

| Case | Day | Upstream bed (node 1) | Outlet bed | Slope (1e-4) |
|---|---|---|---|---|
| Generic, fixed | 60 | 0.9998 m | -0.161 m | 1.16 |
| **Implicit1d, fixed** | 30 | 0.553 m | -0.079 m | 0.63 |
| **Implicit1d, fixed** | 60 | **-1.719 m** | -0.556 m | -1.16 |
| Generic, free (first 60 d of 10-y run) | 60 | 0.977 m | -0.170 m | 1.15 |
| Implicit1d, free | 60 | 0.977 m | -0.182 m | 1.16 |

- **Implicit1d free matches generic free.** The solver difference only shows in the fixed case.
- **Implicit1d fixed is wrong.** The "fixed" upstream bed falls steadily from day 10 (0.991 m) to -1.72 m at day 60. Node 2 follows. Erosion moves inland (node 10 -1.5 m, node 20 -1.0 m). The run is finite, with no solver error, so this is not a visible blow-up. The bed is still a smooth profile.
- Expected behaviour (from section 4): the fixed upstream bed stays at its initial value. This is violated under implicit1d.

**Hypothesis (not yet verified):** `fm_apply_bed_boundary_condition` case `(1)` (`m_fm_bott3d.f90` ~1538-1542) does not zero `blchg(nm)`. A fixed boundary cell therefore keeps whatever sediment change the flow solver gives it. The generic solver probably gives this cell a near-zero flux. The implicit1d (`FLOW_SOLVER_SRE`) sediment fluxes at the boundary are apparently not zero, so the fixed cell erodes. This matches the user-chosen "option B" (zero the boundary contribution). The SRE-specific code in `m_fm_update_crosssections.f90` (lines 218-233) only touches junction ghost nodes, so it is not the cause.

**Implication for TDD:** a failing test for "fixed upstream bed stays fixed" is now available under implicit1d (about 14 s run, 60 days). It should pass after zeroing `blchg(nm)` in the fixed case, and it is a candidate for the f037 TestBench case with `FlowSolver = implicit1d`.

Open: verify the hypothesis (for example by printing `blchg(nm)` for icond 1 at the first morphological step), and decide the fix.

## 18. Implicit1d vs generic: code and output comparison (fixed upstream BC)

Question from user: the bug seems to be exclusive to implicit1d. Find what differs between the solvers in the morphological boundary condition.

**Ruled out (checked in code and output):**
- **`icond` flip by sign of `u1(lm)`** (`m_fm_bott3d.f90` ~1523-1526). The upstream edge `mesh1d_u1` stays positive under implicit1d (0.75-1.07 m/s over 60 d). The flip to free (icond 0) does not occur.
- **Bedload through the upstream edge** (`mesh1d_sbn`, edge 1). Implicit1d and generic are nearly equal (about 3.2e-4 at days 1-10). Implicit1d drops to 4.8e-5 at day 60, as the bed erodes.
- **`kcsmor` multiplier** (`m_fm_bott3d.f90` 238). Set to 1 when no morphopol file exists (`flow_sedmorinit.f90` 495). Same in both solvers.
- **SRE-specific junction code** (`m_fm_update_crosssections.f90` 218-233). Only loops over multivalued ghost nodes `ndx+1..ndx_mor`. Not used for this 1D node.

**Differences found in the solver handoff (candidates):**
1. Under implicit1d, `step_reduce_transport_morpho.f90` skips `u1q1()` and `compute_q_total_1d2d()` (only called when `flow_solver == FLOW_SOLVER_FM`, line 99). Under implicit1d, `u1` comes from `flow_finalize_fm1dimp_timestep.f90` 77-86, averaged from the two end-node velocities `0.5*qpack/waoft`, not from the link flux.
2. Under implicit1d, `flow_run_single_timestep.f90` 70-76 calls the SRE solver, then the morphology step.

**Where the bed change at the fixed cell comes from:**
- `dbodsd(nm)` = sum over links of `e_sbn * wu_mor` (`m_fm_bott3d.f90` 1150-1202), plus erosion and deposition fluxes (`sedflx`, `eroflx`). `blchg(nm)` = `dbodsd / cdryb` (line 1839).
- Case `(1)` (fixed) keeps `blchg(nm)` as this divergence (line 1542 comment). Nothing zeroes it.
- Under generic, the same link flux leaves node 1 without net erosion. So the generic cell balance must come from `sedflx`/`eroflx` at node 1, which is not visible in the output.

**Correction (after section 19):** the hypothesis above is rejected. For the bedload fraction, `sedflx` and `eroflx` are zero at node 1 under both solvers. The whole node balance is the link-flux divergence `trndiv`.

## 19. Mechanism of the implicit1d upstream erosion (fixed upstream BC)

**Output check (scratch `test/local_test/pilot_impl_fixed/dflowfmoutput/c31_map.nc`, `mesh1d_mor_bl`):**
- Implicit1d, node 1: 1.000 (day 0) → 0.991 (day 10) → 0.923 (day 20) → 0.553 (day 30) → −0.229 (day 40) → −1.719 (day 60). Erosion accelerates.
- Generic, node 1: 1.000 → 0.9998 (flat for 60 d). Node 20 erodes slowly in both (0.525 → 0.444 generic at day 60).

**Node 1 balance (instrumented debug build, `dbg_stdout.txt`):**
- `sedflx` and `eroflx` are 0. `dsdnm = trndiv * dtmor`, so the whole balance is the link-flux divergence.
- Per-link flux `e_sbn * wu_mor` at day 1: link 1 = 167.578, boundary link 42 = 167.546 (implicit1d). Generic: 165.081 vs 165.058.
- The mismatch has the same sign in both solvers at day 1. Under implicit1d it grows with the bed: day 12 link 1 = 174.105 vs link 42 = 173.811. The relative mismatch rises from 2e-4 to 1.7e-3. Under generic it decays (`trndiv` −4.7e-7 at day 1 → −6e-8 at day 6).
- Implicit1d `trndiv` at node 1: −6.4e-7 (day 1) → −5.9e-6 (day 12). `dsdnm` = −7.7e-4 → −7.0e-3 kg/m² per morph step.

**Code differences that matter for the boundary links (`lnxi_mor = lnx_mor` under SRE, `m_initialize_flow1d_implicit.f90` 681):**
1. `fm_upwbed.f90` 83, 115, 134, 160: boundary links use the central average under SRE, because the `Lf > Lnxi` branch is dead (`Lnxi` is `lnxi_mor`). Numerically small here, since ghost and inside `sx` are equal (`sbcx` g = i, `DBGB` at dnt=720).
2. `fm_erosed.f90` 1315-1325: under SRE the first loop `do L = 1, lnxi` covers the boundary links. `uau(42)` becomes the average of ghost and inside velocity (`acL` weighting). Under generic it is the Neumann copy `uau(L)=ua(ln(2,L))` from the inside node. **Not yet verified numerically:** the SRE ghost-node velocity `ua(43)` is not printed.
3. `fm_erosed.f90` 656 (`do L = Lnxi+1, Lnx`) is dead under SRE.

**Working conclusion:** the initial mismatch is a feature of the central/average link scheme and exists in both solvers. The implicit1d-specific part is the growth of the mismatch as the upstream bed lowers. The boundary-link velocity (item 2) is the leading candidate for the growth, because it differs from the generic Neumann copy and is not yet checked. Node-1 erosion does not come from `hs`/`u1` in the cell term, which was the section 18 hypothesis.

**Open:** print `ua(43)`, `ua(1)`, `uau(42)`, `uau(1)` under both solvers to test item 2. The `bl(ghost)` and cross-section `bedLevel` path (`fm1dimp_update_network.f90` 129) is not the source, since the mass balance accounts for the erosion.

**Item 2 checked and rejected:** debug output (`DBGB`, dnt=720 and 8640) shows `uau` = 0 at both boundary links under both solvers. Ghost and inside `ucxq_mor` are equal (SRE 1.06175/1.06175; generic 1.05858/1.05857). `sbcx` at the upstream boundary is also equal ghost/inside under both solvers. The velocity path is not the source of the growth.

Note: at the downstream end, generic has `sbcx` ghost 0.8411 vs inside 0.8185 (not equal), while SRE has them equal (0.84138/0.84139). This is a real solver difference, but it is at the downstream end.

**Open:** the mechanism that makes the upstream node-1 mismatch grow under implicit1d is still unidentified. Next candidates: transport gradient sx2 − sx1 as the bed lowers, and `hu`/`ucxq` evolution at the upstream links.

## 20. Step-13 findings and outlet water-level discrepancy (implicit1d vs generic)

**Upwinding correction (replaces the section 19 item 1 claim):** under SRE, link 42 (ghost 43 → node 1, `acl` = 0.5) uses the upwind value `e_sn(42) = sx(ghost)`, as under generic. The index difference does not change the bedload choice here. The "central average under SRE" statement above is wrong for this case.

**Transport-gradient sign flip (`DBGU`, `fm_upwbed.f90`):**
- `sx(ghost) − sx(node1)` at dnt=720: SRE −1.6e-5, growing to about −6.9e-4 at dnt=6480 (erosion at node 1). Generic +2.6e-5, growing to about +1.45e-4 at dnt=15840 (deposition sign, but generic node 1 stays flat).
- At dnt=0 both solvers have equal `sx`. The mismatch comes from the first morph step, so it follows the hydraulic state.

**Stale-bed hypothesis rejected:** `setucxqucyq_mor.f90` SRE uses `hs_mor = hpack − bedlevel`. `bedlevel` is refreshed each flow step by `fm1dimp_update_network` (`flow_initialize_fm1dimp_timestep.f90:63`).

**Ghost bed does not follow node 1 under SRE (`DBGH`, implicit1d fixed run, `pilot_impl_fixed/dbg_stdout3.txt`):**
- dnt=720: node 1 `bedlevel` = 0.999835, `s1` = 5.70903, `hs` = 4.70919. Ghost 43 `bedlevel` = 1.00000, `s1` = 5.70903, `hs` = 4.70919.
- So the ghost bed stays at the initial 1.0 while node 1 erodes. The ghost sits about 0.00017 m above node 1 at equal WL. This is an artificial bed step at link 42 under SRE. Check whether generic keeps the same ghost bed (generic debug not yet printed).

**Outlet water-level discrepancy (new, `pilot_test60` vs `pilot_impl_fixed` map `mesh1d_s1`):**
- The downstream BC is a linear WL ramp (`c31.bc`): 4.713 m at t=0 → 3.77 m at 172800 min. At day 1 the target is 4.7051 m.
- implicit1d node 41 s1 = BC exactly at all checkpoints (day 1 4.7051, day 60 4.2415).
- generic node 41 s1 is about +0.024 m above BC at all checkpoints (day 1 4.7288, day 60 4.2703). The offset is about one link of slope (250 m × 1e-4 = 0.025 m). It is probably a boundary-placement convention difference (ghost WL vs last internal node), not yet proven.
- Upstream node 1 at day 1: generic 5.7217, implicit1d 5.709. Reach drop over 10 km: generic 0.993 m, implicit1d 1.004 m. Equilibrium slope 1e-4 gives 1.000 m.
- Impact on the reported bug is not yet established. Both solvers have the same upstream Q and the same initial state, but different outlet placement, so the upstream depth differs by about 0.014 m from day 1.

**Open questions for the fix direction:**
1. Which outlet WL convention is correct for implicit1d (SRE places the BC at node 41; generic one link further)? Compare against the kernel boundary treatment in `m_initialize_flow1d_implicit.f90` and the WL BC handling in the generic path.
2. Why the SRE ghost bed is not updated with node 1 and whether the generic ghost bed is updated.
3. Whether the sx sign flip is a consequence of (1) and (2), or an independent index problem.

## 21. Time-aligned ghost vs node-1 comparison (`DBGT`, `fm_erosed.f90` after `sxtot`)

- Records keyed by `time1` (not call index). Ghost is cell 43, node 1 is cell 1.
- t = 120 s: `sbcx` ghost = node 1 in both solvers (SRE 0.577060, generic 1.75281). Ghost and node 1 `ust2` are equal.
- Bed-slope reflection: `dzdx(ghost)` is 0 under SRE and −dzdx(node 1) under generic. The reflection loop `do L = Lnxi+1, Lnx` (`fm_erosed.f90` 656) is dead under SRE because `lnxi_mor = lnx_mor` (`m_initialize_flow1d_implicit.f90` 681). This confirms item 3 above.
- **Rejected as the cause (scratch experiment):** restoring the flow-side `lnxi` in that loop gives `dzdx(ghost) = −5.2e-3` under SRE. Node 1 still erodes to −1.719 m and the transport values are unchanged. The source was reverted (`git checkout --`) and the binary rebuilt.
- Late times (t ≈ 5.18e6 s, SRE): `sbcx` ghost 0.0975 vs node 1 0.1284, so node 1 loses sediment. `ust2` ghost 0.00187 vs node 1 0.00203. Generic: ghost 1.1029 = node 1 1.1027, `ust2` equal.
- Interpretation: the ghost/node-1 hydraulic and transport state stays equal until node 1 erodes, then the two diverge. The first small imbalance is the open question, not the late-time feedback.

## 22. Current assessment: implicit1D fixed-upstream erosion

This section supersedes the unverified explanations in sections 17-21 where they conflict. The original generic-solver boundary-condition test plan remains a separate scope; this investigation concerns the additional implicit1D-specific failure.

**Assessment:** the fixed-bed condition is applied to the upstream ghost cell, but that does not prevent the adjacent interior cell from changing under the sediment-flux divergence. The implicit1D failure is not explained by `fm_apply_bed_boundary_condition` simply neglecting the condition or by a nonzero sediment source at node 1. The evidence instead points to inconsistent ghost-cell state used to calculate sediment transport when the fixed ghost bed differs from the eroding interior bed.

For implicit1D, `flow_finalize_fm1dimp_timestep.f90` copies the free-surface elevation from the mapped SRE node into `s1` for the FM node and its ghost. `setucxqucyq_mor.f90` likewise obtains the ghost's `ucxq_mor` and `hs_mor` from that mapped node. The ghost bed `bl(ghost)`, however, remains fixed. In `fm_erosed.f90`, the local depth `h1 = s1 - bl` and the Chézy coefficient are calculated using the ghost's own bed, while the copied velocity/depth-derived state follows the interior node. Once the interior bed erodes, these quantities no longer describe one consistent hydraulic state. Generic1d2d3d does not show the same growing mismatch in the pilot.

**Evidence from the 60-day pilot and debug output:**
- With a fixed upstream bed, implicit1D node 1 erodes from 1.000 m to -1.719 m; generic1d2d3d remains at 0.9998 m. With a free upstream bed, the two solvers agree closely.
- At node 1, `sedflx` and `eroflx` are zero; the balance is the bedload link-flux divergence (`trndiv`). The initial link-flux mismatch is small and has the same sign in both solvers. It grows under implicit1D as node 1 erodes, but decays under generic1d2d3d.
- At late time, the implicit1D ghost has lower `sbcx` than node 1 (0.0975 vs 0.1284) and lower `ust2` (0.00187 vs 0.00203). This is consistent with the growing erosion feedback, but these late-time differences alone do not identify what first creates the mismatch.
- A scratch experiment that supplied a depth-consistent ghost state (`hs_mor = s1 - bl(ghost)`, with velocity adjusted for depth) kept node 1 at 0.9998 m and balanced the boundary flux to about 1e-7. This supports the inconsistent-state diagnosis, but the experiment was reverted and has not been rerun as a controlled regression.
- The bed-slope reflection difference at the ghost was tested and rejected as the cause: restoring that reflection did not change node 1 erosion or transport.

**Still unresolved:** the first small link-flux mismatch at the initial fixed-bed state, and the precise code-level change that removes it without disturbing other implicit1D boundary behaviour. Therefore, treat the mixed ghost state as the leading mechanism for the growing error, not yet as a fully proven root cause. Do not fix this by blindly zeroing `blchg(nm)`: the fixed condition applies to the ghost bed, while the interior sediment budget is distinct.

**Proposed next steps:**
1. Reproduce the depth-consistent ghost experiment from a clean baseline and record the exact code change, case inputs, and output comparison.
2. Trace the initial link-flux mismatch under both solvers before choosing the permanent implementation; retain the boundary-state and flux diagnostics in the investigation.
3. Add a focused implicit1D regression based on the fixed-upstream pilot. Keep it separate from the generic1d2d3d equilibrium-slope case, which currently passes and does not reproduce the implicit1D failure.
4. Re-run the regression and relevant kernel tests after the fix; no source fix or regression test is implemented by this plan update.

**Separate unverified lead:** `fm_change_in_sediment_thickness` may skip additional implicit1D junction nodes because a condition uses `ndx` after it is renamed to `ndx_mor`. This is not established as related to the upstream-boundary failure; check it independently against the junction-node loop bounds and a junction case before changing it.
