# Implementation plan — Immersed Boundary Method (IBM) POC in Delft3D FM

Plan produced from [IBM_Delft3D_FM_implementation_plan_prompt.md](./IBM_Delft3D_FM_implementation_plan_prompt.md).
Reference method: [Canestrelli16.md](./Canestrelli16.md) (Canestrelli et al., 2016).

Evidence labels used throughout:

- **[V]** verified in this repository (path:line cited, paths relative to repo root);
- **[P]** requirement/statement taken from the paper;
- **[R]** recommendation or design decision of this plan;
- **[A]** assumption not yet verified — each one is assigned to the spike in work item W0.

Abbreviation: `K = src/engines_gpl/dflowfm/packages/dflowfm_kernel/src`.

## 0. Resume point (living section — update at every stop)

**Where to start (updated 2026‑12‑11):**

- **Decided by the user (2026‑12‑11):** merge under bank motion is ON. The moving-bank case is **c36** (`c36_channel_oblique_ibm_bedload_bank_retreat`, plan ID M1b, merge 0.01, retreat 0.30 / 0.1 Pa, no zero-transport control). Small-cell merging is re-selected at every accepted bank move. Acceptance: 8 h run completes, residuals within tolerance, no velocity spike above ~2.1 m/s (BE-G0 D-h, D-i).
- **Decided by the user (2026‑12‑11): D-S3 = (a).** Water and bed mass move through the patch remap when a bank move toggles a merge (§9.3.1 S3). Earlier text saying S3 is blocked is superseded.
- **Next action (2026-12-16):** keep geometric Perot weights (M3) and c36's configured 1% merge threshold. Storage-floor-aware retention removes the first release spike, but late bank-adjacent link velocities still exceed the criterion; raising the threshold to 10% worsens the result. Inspect the active-link flux/velocity reconstruction and bank-cell transition around the late peaks; S7(c), S8 acceptance, the IBM-off regression and S9 remain open.
- **Done in 2026‑12‑11 session (no Fortran change):** c35 merge 0.01 (fixed-bank baseline); c36 added to `doc/generate_cases.py` and generated (`input/` git-ignored, MDU keys verified); BE-G0 updated for merge under motion.
- **Stale statements below are marked "Superseded" or "Historical".** Where a line and the 2026‑12‑11 decision disagree, the 2026‑12‑11 decision applies.

**Bank erosion Step 1 (2026-12-11):** The opt-in serial prototype is implemented
in the STM morphology step. It reclips the pristine Cartesian mesh with fixed cell
and link indices, conserves local water volume, and transfers the swept bank
solids to the adjacent wet mixed bed. Prescribed and threshold-controlled retreat
are exercised on **c35**. The calibrated 8 h run at erodibility 0.30 and critical
shear 0.1 Pa retreated 23.139 and 17.125 m without the late velocity spikes seen
at higher erodibilities. See [§9.3](#93-step-1-impermeable-moving-banks-with-bedload)
for settings, validation and limitations. These retreat numbers were measured with
merging OFF; they are re-measured on c36 (merging ON). The generated c35 is the
fixed-bank baseline (merge 0.01), c36 is the moving-bank case, c06 remains a separate
flow-only case, and no new TestBench reference outputs have been generated.

**Morphodynamics planning update (2026-11-30):** §9.2 is the proposed next-phase plan. Its step 1 (the retreat prototype) is implemented in §9.3; the remaining items are not yet approved. It supersedes the earlier *static-bank
phase* exclusion for future work, not the historical decisions or evidence below. In particular,
the earlier suggestion that unchanged indices alone make moving-bank remapping trivial is not an
accepted design: water, sediment, merged cells and newly active/inactive regions need explicit
conservative treatment. The proposed first integration target is a derivative of c06, not a
replacement of its existing flow-only regression.

**Status (2026‑11‑11): mechanism (i), small-cell merging, works at 1 h and 8 h; default path unchanged.**
- Tests after the final style fixes: `cmake --build build_dflowfm_debug` exit 0; `ctest -R 'test_ibm|test_mdu'` 47/47; full kernel `ctest` 298/298.
- Style: the single-line `if` statements and the over-long lines introduced by this work were converted (fortran.instructions.md).
- **Decided (user, 2026‑11‑11): keep the threshold merge (24 cells in c05 at `ImmersedBoundaryMergeAreaFrac = 0.01`).** The 8 h result above is for this 24-cell set. **Superseded (user, 2026‑12‑11): banks now move in c36; see §9.3.1.** Historical (2026‑11‑11): *banks stay static for this phase* (no topology rebuild; see §9.1).
- Flooding/drying and morphology challenges and the decisions they require are in §9.1.
- Option-interaction matrix (§5.7) and self-check (§12) were merged from the planning prompt; this file is the only plan. Open self-check items are listed in §12.
- Code: `ImmersedBoundaryMergeAreaFrac` (default 0.01, range [0, 1]; 0 disables) → `ibm_select_small_cell_merges` (m_immersed_boundary.f90), called from `cutcelwu_ibm_union` (cutcelwu.f90) via `cutcelwu_merge_small_cells`. MPI (`jampi > 0`) is supported: the owner decides each merge, ghost copies within 2 cell layers apply the decision, merged wet polygons are copied to ghosts, and an out-of-reach stencil is a collective error.
- Geometry fix (option (a)): the merge target's wet polygon is the union of its own wet region and the merged cells' wet regions. The region is built as the group bounding box minus other flow cells minus solids (`ibm_clip_region_by_solids`).
- Failures on the way:
  - Index 15 (`wet link face could not be recovered`): a rewired link kept the face of the original cell, which was not on the target's wet polygon. Fixed by the union above.
  - Index 7 (same error after the union): the union's top edge runs through the face endpoint (25, 75), but the endpoint is not a polygon vertex because clipping dropped the collinear vertex. `ibm_measure_wet_face` counted vertices only. Fixed by also counting the overlap of polygon edges lying along the face (`ibm_measure_wet_face`, m_immersed_boundary.f90 ~1421–1480).
- Tests: `test_small_cell_merge_selection`, `test_small_cell_merge_blocked`, `test_wet_face_along_merged_edge` in `test_ibm_geometry.f90`. `ctest -R 'test_ibm|test_mdu'` → 47/47 pass.
- c05 1 h with `ImmersedBoundaryMergeAreaFrac = 0.01` (`input_work/run_merge1h_v4.log`, `input_work/dflowfmoutput_merge1h/`): exits 0. Face 8 velocity is 0 (merged). Max |u| is 2.10 m/s at cell 164 (baseline 3.59 m/s at cell 8). Cell 73 is 2.04 m/s.
- Key-off regression (`input_work/dflowfmoutput_keyoff_1h/`, `run_keyoff_1h.log`): bit-identical to the baseline at 1 h (max diff 0.0 for ucx, ucy, s1).
- **Full IBM-off regression (2026‑11‑11): 33/33 f600 cases bit-identical** to the pre-IBM baseline (`8079e737ae`, built in a temporary worktree). Current build `build_dflowfm_debug/dflowfm_cli_exe/dflowfm`. Both binaries ran the same staged inputs (`build_regression/ibm_off_inputs/`), with `ImmersedBoundary = 0` in the 13 IBM cases and `OMP_NUM_THREADS=1`. Every variable in each `*_map.nc` and `*_his.nc` was compared byte for byte (`build_regression/compare.py`, run with the testbench venv). Run and compare with `build_regression/run_case.sh` and `build_regression/compare.py`. Scope caveat: c06 (MPI case) was run serially with IBM off, so MPI IBM-off is not covered.
- 8 h merged run (`input_work/c05_merge8h.mdu` → `input_work/dflowfmoutput_merge8h/`, `run_merge8h.log`): **completes, exit 0, no errors** (simulated 8 h; timeloop ≈ 3.5 min wall). Max |u| is 3.57 m/s at 2 h onward for the baseline and **2.09 m/s from 1 h onward** with merging, steady to 8 h (no growth, unlike the floor run). Cell 8 is merged (`ba` = 0). Cell 164 (2.09 m/s, `ba` = 62.5) is the new maximum. It was already 2.12 m/s in the baseline, so the remaining ~2 m/s level is a general feature of clamped cut cells, not a new spike.
- Scope of the merge: the selection uses the **true** wet fraction (below `ImmersedBoundaryMergeAreaFrac` of the full area), so it merged **24 cells**, not only face 8. All 24 had the clamped solver storage of 62.5 m². Their storage is removed, which lowers total storage by 1451 m² out of 1.5 × 10⁶ m² (≈ 0.1 %). The targets gain only 48.5 m² in total, because the merged target's extra area is its own wet overlap.
- Count of Numlimdt (Courant-limit events): 45 272 baseline vs 43 424 merged at 8 h (cumulative).
- `input_work/c05_channel_oblique_ibm.mdu` is the baseline (key removed, TStop 8, OutputDir `dflowfmoutput`).
- Morphodynamics: merges and merged polygons must be recomputed whenever the bank geometry changes. Historical (2026‑11‑11, static banks). Superseded 2026‑12‑11: the merge is re-selected at each accepted bank move (§9.3.1).

**Current investigation (2026‑11‑09):** c05 runs to completion but one small cut cell carries an unrealistic velocity (~3.5 m/s, see the colour plot of `mesh2d_ucmag`). The cell sits at x 25–50 m, y 50–75 m, next to the oblique solid boundary, and is almost fully solid.

Run used for evidence: `test/deltares_testbench/data/cases/e02_dflowfm/f600_ibm/c05_channel_oblique_ibm/input_work/` (debug `dflowfm-cli`, built from the current tree). Outputs are in `input_work/dflowfmoutput/`.

Findings so far (2026‑11‑09):

- Red cell = face 8 (1‑based; python index 7), x 25–50, y 50–75. Solver `mesh2d_flowelem_ba` = 62.5 m².
- Analytic wet area from `solid_001.pol` / `solid_002.pol` (clipping, all 10 680 faces) = **0.29 m²**. Only 78 faces differ, and they are all clamped to 62.5 m² (= 0.1 × 625 m²).
- The clamp is `ba(n) = max(wet_area, baorgfracmin * full_area)` at `cutcelwu.f90:1026`. In c05 `Baorgfracmin = 0.1` is set explicitly in `[numerics]` (mdu line 20), so it is not the `ImmersedBoundaryMinAreaFrac` default.
- Edge wet widths are **not** clamped: left edge 0.56 m and top edge 1.04 m match the analytic values. Edge flux through the left edge is 7.4 m³/s, so the edge velocity is 3.1 m/s (`u1`), and the cell-centre velocity is ~3.6 m/s.
- Working hypothesis: the storage area is floored to 10 % while the flow area is true, so the velocity is q / (true width × depth), which is inflated by a sliver-shaped cut cell. Still to confirm: the flux through the sliver is 36× the average channel flux per metre width (7.4 m³/s / 0.56 m vs about 0.36 m³/s per m), which suggests the momentum/flux on that edge is not physically constrained.

Further findings (2026‑11‑09, second pass):

- Edge momentum: `u1 = ru − fu·Δs1` (`compute/u1q1.f90:80`, `:100`). `fu = cu·bui`, `ru = du·bui`, `bui = 1/(dti + advi + frL)` (`compute/furu.f90:163–213`). The edge velocity does not use `wu` or `ba`. `wu` enters only through `au = hu·wu`, which sets `q1 = au·u1`.
- IBM pressure gradient: `gdxi = ag·dxi_wet` for cut links (`compute/furu.f90:150–154`). `dxi_wet = 1/max(dn, dmin)`, with `dmin = 0.25·dx` (`prepost/m_immersed_boundary.f90:1035`). The wet-centroid distance is physically consistent, so this is not a formula error.
- Mass balance at face 8 is consistent: inflow 7.44 m³/s (left) equals outflow 7.44 m³/s (top). Its bottom and right edges are dry.
- Working hypothesis (bottleneck): the upstream column of cells carries roughly 8–9 m³/s (157 m³/s over ~441 m of normal width, times 25 m). Face 8 is the only wet opening for that column, so the whole flux passes through its 0.56 m left edge. The velocity is then q/(wet width·depth) ≈ 7.4/(0.56·4.18) ≈ 3.2 m/s. This is a staircase throat effect of the cut-cell representation, not a numerical bug. It is not yet confirmed against the flux of the upstream column.
- Experiment `exp_baorg_1e-4/` finished (8 h). Its results are in the checklist below.

Next steps (tick off as done):

- [x] Identify the face index of the red cell and its neighbours.
- [x] Extract `mesh2d_flowelem_ba`, `mesh2d_s1`, `mesh2d_ucx/ucy`, `mesh2d_u1`, `mesh2d_q1` for that cell.
- [x] Compare the solver wet area with the analytic clipping result (mismatch found: storage floor).
- [x] Find where the edge velocity `u1` is computed from `q1` and the edge wet width (see second pass above). The storage floor does not drive `u1`.
- [x] Check whether the 1e-4 experiment finishes (done, 8 h). Final face velocity: baseline 3.57 m/s, `Baorgfracmin = 1e-4` 3.90 m/s, so the storage floor is ruled out. Both runs: 214/227 faces above 1.5 m/s.
- [x] Decide the fix with the user. **Decision: option (a), floor the partly wet edge width to a fraction of the full edge length.**
- [x] Add opt-in key `ImmersedBoundaryMinEdgeWidthFrac` (default 0 = off, so default behaviour is unchanged). Wired through `m_flowparameters.f90`, `unstruc_model.f90` (read, validate in [0, 1], write), and `test_mdu_file_read_write.f90`.
- [x] Apply the floor in `cutcelwu_ibm_union` (`cutcelwu.f90`, after the per-cell loop). Only partly wet edges (`0 < wu < wu_full`) are raised, so dry faces stay closed.
- [x] Rebuild the debug binary and run the unit tests. First attempt failed at initialization: `ibm_build_geometry` (`m_immersed_boundary.f90`, wet-face check) compares the polygon width with `edge_frac` and reported "wet-face width mismatch on link 8" (polygon 0.0225 vs cutcelwu 0.1). Fix: `ibm_build_geometry` takes an optional trailing `min_edge_frac` (passed from `flow_geominit.f90`). A floored edge (`edge_frac == min_edge_frac` and polygon width smaller) is accepted; any other mismatch still errors. New unit test `test_floored_wet_edge` (`test_ibm_geometry.f90`) covers accept, reject without floor, and reject a non-floor mismatch. Result: 45/45 IBM and MDU tests pass.
- [x] Run c05 in `input_work/` with the key set to 0.1. **Result: the floor makes the run worse and it aborts.** Speeds at matching times (baseline vs floor): 1 h face 8 = 3.59 vs 7.02 m/s, max 3.59 (face 8) vs 109.8 (face 5569); 2 h face 8 = 3.57 vs 21.1, max vs 126.6 (face 5555); 3 h face 8 = 3.57 vs 15.9, max vs 191.7 (face 5555). Faces above 1.5 m/s at 3 h: 214 vs 2403. The run then stopped at 3h23m with `ERROR: Average computational time step below threshold: 0.9346E-03 < 0.1000E-02`. Baseline reaches 8 h cleanly. Evidence: `input_work/dflowfmoutput_floor0.1_aborted/`, baseline: `input_work/dflowfmoutput_baseline_bafloor0/`. Conclusion: widening partly wet edge conveyance without matching storage destabilises the solver. The "larger wu, lower u" hypothesis is rejected.
- [x] **Decision (user, 2026‑11‑10): revert the floor and investigate further.** Reverted all kernel and test changes (`git checkout`, only the floor work was uncommitted). Removed the key from `input_work/` mdu. Rebuilt `dflowfm-cli` and `test_dflowfm_kernel_gtest`. `ctest -R 'test_ibm|test_mdu'`: 44/44 pass.

Direction from user (2026‑11‑11): **no ad‑hoc velocity limiter**. Work on steps 1 and 2 below first.

Next steps (investigation, no code change yet):

- [x] **Step 1, staircase throat (done 2026‑11‑11, baseline t = 8 h).** Flux through the vertical line x = 25 m, per 25 m band (eastward): band y 50–75 (face 8 row) = 7.4 m³/s; band 75–100 = 156.6; 100–125 = 103.8; 125–150 = 123.4; most others 106–114. The bank line `y = 61 + 0.5375·x` passes y ≈ 74.4 at x = 25, so the wet part of the face 8 band is only the top ~0.56 m. Unit flux there is 7.4/0.56 ≈ 13 m³/s/m, against ≈ 6.3 m³/s/m in the free band above (≈ 1.5 m/s) and ≈ 4.4 m³/s/m channel average. **Result:** the sliver carries about twice the unit flux of the free channel. The "8–9 m³/s column" estimate in the text above was too rough. The throat hypothesis is partly confirmed (the sliver is bank-trapped and its flux is set by link widths and momentum), but the sliver's unit flux being higher than its neighbours is not physically expected for a wall-adjacent strip. Not yet checked at 1 h or 2 h. **Checked (2026‑11‑11):** the band fluxes are the same at 1 h, 2 h and 8 h (band 50–75: 7.5 / 7.4 / 7.4 m³/s; band 75–100: 156.6 at all times). So the throat flux is steady, not a start-up transient.
- [x] **Step 2, storage clamp vs time step (done 2026‑11‑11).** Correction: the log column "Interval-averaged time step" (≈ 0.07–0.1 s) is not the solver dt. The `.dia` gives `total/(dnt·ndx) = 2.52e‑6 s`, which implies about 10 200 steps over 8 h, so the mean dt is about 2.8 s. `mesh2d_Numlimdt` confirms it: 9 815 of 10 069 Courant-limit events come from **face 73** (1‑based; x 162.5, y 137.5). Its wet storage is 65.2 m² (not clamped, since 65 > 62.5). It passes 62.5 m³/s, giving `dtsc = CFLMax·vol/outflow ≈ 0.7·(65.2·4.05)/62.5 = 2.96 s`. This matches the solver's limiter. Face 8 is not the limiter. Its clamped storage (62.5 m²) gives `dtsc ≈ 24.7 s`. With the true wet area (0.29 m²) it would be `0.7·(0.29·4.19)/7.44 ≈ 0.11 s`, which matches the earlier 1e‑4 run. **Result:** the clamp is load-bearing for the time step. It is what keeps the global dt near 3 s. Removing it drives dt to about 0.1 s (about 30× more steps), so it cannot be removed as a fix. Face 73 is a second small-storage cut cell (10 % wet) with a large throughput and is the stability limit at about 3 s. The clamp hides this from face 8, but it is not the same mechanism as the velocity spike.
- Useful checks: `Wrimap_flow_analysis = 1` (`[output]`, `unstruc_model.f90:2219`) writes the time-step analysis table. It was off in the baseline run. Map variables for Courant: `mesh2d_Numlimdt`. Post-processing script: `/tmp/ibm_flux_analysis.py` (scratch).
- [x] Decide the remaining options with the user. Resolved: (b) merging, as mechanism (i) (2026‑11‑11); (c) velocity limiter rejected (direction 2026‑11‑11).
- [x] Delete `exp_baorg_1e-4/` (storage-floor experiment, finished and recorded above). Keep `dflowfmoutput_baseline_bafloor0/` and `dflowfmoutput_floor0.1_aborted/` as evidence.
- [x] **Decision (user, 2026‑11‑11): mechanism (ii) area-weighted coupling; key `ImmersedBoundaryMergeAreaFrac` default 0 (off); target = largest wet-area neighbour sharing a wet edge.**
  - **Caveat (raised before coding, 2026‑11‑11):** under (ii) the small cell keeps its own links, so its 0.56 m wet edge width and the edge velocity `u1 = ru − fu·Δs1` are unchanged. Storage merging should fix the dt bottleneck (face 8 dt ≈ 0.11 s true vs 25 s clamped), but it is not expected to lower the ~3 m/s speed. Only (i) rewiring widens the throat.
  - **Superseded (user, 2026‑11‑11): switch to mechanism (i), rewire links to the merged neighbour.** Target: lower the ~3 m/s speed at the throat.
  - **Target rule corrected (2026‑11‑11, geometry check).** "Largest wet-area neighbour" is wrong. For face 8 it picks the north cell U (470.8 m²). Merging into U keeps the 0.56 m west sliver as the throat, so it does not fix the speed. The rule is: merge the small cell S into the wet neighbour across its **narrowest** shared wet edge. For face 8 this is L (west, shared edge 0.56 m → L ∪ S throat 1.05 m, the north edge). Narrowest-edge is also flow-direction independent and a pure function of geometry. Estimate (untested): throat velocity ≈ 7.4/(1.05·4.19) ≈ 1.7 m/s, down from ≈ 3.1 m/s at the sliver.
  - **Alias overlay design for (i) (proposed, not yet coded).** Keep link indices, cell count, `ndx`/`lnx` and `ba_full` unchanged. For merged S with target N:
    1. **Storage is not transferred (decision, 2026‑11‑11, implementation; init merge only).** For merges that toggle during bank motion this is open as D-S3 (§9.3.1). `ba(S) = bai(S) = 0`; `kfs(S) = 0`. S's unclamped wet area is not added to `ba(N)`, because `ibm_measure_wet_polygon` ([m_immersed_boundary.f90:292](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/m_immersed_boundary.f90)) rejects an `area_used` that differs from the polygon-based area, and N's polygon is not unioned with S. Cost: about 0.16 % of N's area (0.29 m² of 182 m² for face 8 → L). Flag for morphodynamics.
    2. The internal S–N link: `wu = 0` (dead).
    3. Each live link of S to X ≠ N: replace S by N in `ln` for that link. Keep its geometry (dx, csu, snu, xu, yu).
    4. `netcell(N)%lin`: reuse the dead internal-link slot, keeping the sign convention. Realloc only if N needs more slots.
    5. The rewired link's normal distance is the original S–X distance. This is exact in c05 (L and S share a y-centre) and an approximation in general (document it).
  - **Consistency arrays found for the overlay (2026‑11‑11, code read).** The overlay must update more than `ln`:
    - `nd(k)%ln` / `nd(k)%lnx`: signed cell→link adjacency. Convention from [flow_geominit.f90:868-871](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/flow_geominit.f90): `nd(k1)%ln = −L`, `nd(k2)%ln = +L`. A rewired link moves its entry from S to N with the same sign.
    - `lncn(:, L)` holds net nodes, not flow cells (checked 2026‑11‑11). It needs no remapping. `netcell%lin` is net-link level and is not used by the overlay.
    - `lnn` is not a flow-geometry array (only a network array in `m_netstore.f90`). Do not use it.
    - `LLkkk` (Coriolis stencil, `icorio > 40`) has no readers outside `inifcori`, so a rewired link cannot leave a stale stencil.
    - `ba`, `bai`, `kfs`, `wu` (internal link = 0), and `numlimdt` is handled by the existing Courant path.
    - **Insertion point:** right after `cutcell_list(n12, 3)` ([flow_geominit.f90:1267](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/flow_geominit.f90)). There `nd`, `ln`, `lncn` and `wu/ba` all exist. `lne2ln` and the net-level `netcell%lin` are not needed for the overlay. The restart path (`update_ibm_wet_bed_after_restart`, [flow_flowinit.f90:978](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/flow_flowinit.f90)) also needs the overlay re-applied.
  - **Morphodynamics solution (proposed, 2026‑11‑11).** Because cell and link indices do not change, `s1`, `u1` and `q1` need no remapping. The merged cells share one head, so un-merging gives `s1(S) = s1(N)` and conserves volume. Keep pristine copies of `ln`, `netcell%lin`, `lnn` and `ba`. On each geometry update, recompute the merge selection and overlay from those copies, so un-merge is trivial. Only `ba` and the overlay change. A full topology rebuild is needed only if the cell or link count changes (not in this design). Limitation: the link's dx and bed geometry still come from the original cell pair, so the rewired link is an approximation for large bank moves.
  - **Resolved (user, 2026‑12‑11): re-select the merge at each accepted bank move** (§9.3.1). The rebuild cost is accepted for the serial slice (BE-G0 §3). Historical concern follows. **Historical concern (morphodynamics, superseded by the decision above).** Bank lines will move later, so small-cell sets change and the rewiring would have to be redone. Assessment: the plan keeps banks static for now (§5 / line ~395 "Bank erosion… separate plan"), and §5.3 M2 already re-evaluates `bl` of cut cells after `bathyupdate`. A topology change is more than that, since FM sizes `ndx`, `lnx`, netlinks and `Cutcelllist` at init. Rewiring on every morph step would need a full topology rebuild plus remapping of `s1`, `u1`, `q1` between the old and new mesh. So it is a real problem for morphodynamics, but not for the static-bank goal. Mitigation to evaluate: make the merge a pure function of the current cut-cell geometry (same rule each time the geometry is built), so a future rebuild reuses the same code path. Decision needed: proceed with (i) for static banks while flagging the morph rebuild cost, or first design the topology-change path.



---

## 1. Executive summary and recommendation

**Feasible without a new solver.** FM's 2D discretisation on a Cartesian mesh is already a
staggered C‑grid [V]: water levels `s1` at cell centres, one face‑normal velocity `u1` per flow
link, and continuity as a finite‑volume balance `a1·(s1−s0)/Δt + Σ ±au·u = qin`. That is the same
variable arrangement as Delft3D 4, but without its ADI splitting.

The most important finding is that **FM already implements the cut‑cell half of the paper** [V].
Setting `[geometry] Cutcelllist` makes `cutcelwu(5)` Hido the following:

- shorten each cut edge's `wu` to its active (fluid) length;
- replace `ba` by the area of the active polygon;
- close fully solid links;
- optionally floor small cells (`Baorgfracmin`).

Continuity then stays exactly conservative with respect to the modified `ba`/`wu`, because
`s1ini`/`s1nod`/`volsur` only use those arrays. What FM does **not** have is the momentum side:

- the immersed segment is not a wall: `walls` is built only from closed net links;
- all momentum terms on cut links still use uncut geometry: `xz`, `dx/dxi`, `acl`, and (with
  `BedlevType = 1`) cut‑cell bed levels sampled at `xz`, possibly inside the solid. So the pressure
  gradient uses wrong positions for `s1`;
- cut‑cell centre velocities (`ucx`, `ucy`) are reconstructed with ad‑hoc weights (uncut
  centre‑to‑face distance, normalised by the sum of weight magnitudes, not the wet area) and no
  boundary constraint;
- there are no image‑point or ghost values for stencils that reach into the solid;
- there is no Cartesian‑mesh guard, no IBM diagnostics and no test coverage of FM cut cells
  (no FM `Cutcelllist` TestBench case was found).

**Recommendation [R]: Strategy 2.** Add an opt‑in IBM geometry/pre‑processing layer plus narrowly
scoped momentum hooks, and keep the existing FM solver (`step_reduce_hydro`) unchanged:

1. **Opt‑in and guard.** Add `[numerics] ImmersedBoundary = 1`. It requires `Cutcelllist` (reused
   as the bank‑polygon input in the POC), a proven Cartesian 2D mesh, `kmx = 0`, `jsferic = 0` and
   `FlowSolver = generic1d2d3d`. Anything else is a fatal `mess(LEVEL_ERROR, …)` naming the
   failed criterion.
2. **Geometry module.** A new module `m_immersed_boundary` builds its own geometry independently
   from the polygon and checks it against `cutcelwu`'s `ba`/`wu`:
   - cell classification (fluid / cut / solid / ghost);
   - boundary segments, normals and area/edge fractions;
   - boundary intercepts (BI), image points (IP) and bilinear stencils.

   This makes it the future source of truth for a moving bank.
3. **Momentum on cut cells (substantial — see §5.3).** Today, cut cells change only the
   continuity equation. Every momentum ingredient on and next to cut cells still uses the
   **uncut** geometry: cell centres `xz`, link distances `dx/dxi`, interpolation weights `acl`,
   Perot reconstruction weights, and cut‑cell bed levels sampled at `xz` (possibly inside the
   solid). Four changes are needed:
   - **M1 — pressure gradient.** Make `g·dxi·Δs1` consistent with `s1` being the mean over the
     *wet* polygon. Step 1 is implicit: a normal‑projected wet‑centroid distance. Step 2 is an
     explicit tangential (non‑orthogonality) correction, which needs a stability study. This is
     the dominant near‑bank error and maps to paper §3.2.1, §3.2.2.2 and App. A.
   - **M2 — cut‑link geometry.** Use wet‑geometry `acl`, and with `BedlevType = 1` (decided,
     required for morphodynamics) evaluate cut‑cell `bl` at the wet centroid.
   - **M3 — velocity reconstruction.** Perot reconstruction over the wet polygon, with the
     immersed segment as a zero‑flux face. It is exact for any constant velocity tangential to
     the wall, so free slip is built in.
   - **M4 — small cut edges.** Treat advection on edges with a small wet fraction (paper Fig. 3d).

   M1 step 1, M2 and M3 are in the **first** slice. Ghost‑cell reflection (paper Eqs. 19–20) is
   needed only for higher‑order advection stencils that reach into solid cells, and comes in the
   second slice.
4. **Verification.** Use the paper's §4.1 oblique uniform‑channel case in four variants: aligned
   control, staircase, FM cut cells only, and IBM. §4.1 is **insensitive** to the M1 error,
   because the surface gradient is parallel to the bank. So the first slice also includes:
   - a **closed oblique basin with wind set‑up** (zero‑velocity equilibrium under a gradient
     oblique to the bank);
   - the **annular channel** (§4.2), which has a gradient across the channel;
   - an along‑channel **momentum‑budget** metric.

   These run as TestBench cases for regression, plus a versioned analytical‑metrics script for
   acceptance. Fortran gtest (`f90tw`) unit tests cover geometry and the discrete operators.

Do **not** add a new `FLOW_SOLVER_*` branch in `flow_run_single_timestep` for the POC. IBM changes
geometry and explicit momentum terms, not the time‑integration driver. That select‑case remains the
right place for a later dedicated Cartesian solver (Strategy 3).

The FM scheme is θ‑implicit only in the water‑level gradient and explicit in advection and
viscosity, so the paper's unconditional‑stability argument for ADI **does not transfer**. The
time step is limited by `cflmx·vol1/Σq_out` per cell (`setdtorg`), so small cut cells reduce Δt.
The POC limits this with the existing `Baorgfracmin` floor and makes the resulting area error
visible in diagnostics. Accuracy targets are staged: first order near banks first; second order is
not claimed.

**Momentum conservation.** Neither the paper nor FM is discretely momentum‑conserving. The paper
claims mass conservation only and uses non‑conservative finite‑difference advection. FM's
`iadvec = 33` sums momentum fluxes per cell with telescoping face fluxes, then interpolates them
to each link. Physically, a bank also exerts a normal pressure force. The verifiable requirements
are therefore:

- zero momentum flux through the immersed segment (structural: no face exists there);
- zero tangential wall force (free slip);
- no spurious force from inconsistent cut‑cell geometry, which is the M1/M2 risk.

The last one is measured by the momentum‑budget and wind set‑up tests (§7–§8).

**Strategy checkpoint.** M1 step 2 may need a partially implicit correction, as the paper reports.
That would add couplings outside the 2‑point link stencil that `s1ini` assembles via `ccr(Lv2(L))`.
If it does, this is the evidence to move to Strategy 3, or to extend the matrix. That decision is
taken at Checkpoint E (§10).

### 1.1 Implementation status and review findings (review of 2026‑10‑31)

Branch `all/poc/UNST-10481_IBM_bank_erosion`, compared against its merge base `4877ed02e5`
(8 commits; 14 source files, about 3,100 added lines). The review traced every source change
against this plan, ran c05 and c02 (Debug build, focused targets `dflowfm-cli`, `dflowfm_dll`,
`dimr`), and made a short scratch run of the annulus cut‑cell case c08 with `Conveyance2D = -1`.

**Status per work package.**

| WP | Status | Notes |
|---|---|---|
| W0 | Not delivered as a note | Pre‑implementation trials exist (§7.2 items 6–7); A1–A11 and the M1 error measurement are still open. |
| W1 | Implemented | All six keywords read, validated and written only when non-default; U23 round trip passes. F4–F6 validation fixes are in place. |
| W2 | Implemented | `ibm_check_cartesian` + MPI verdict reduction; U1–U8 pass. Grid spacing/origin reductions are also in place; formal U36 owner/ghost assertions remain. |
| W3 | Implemented, **design deviation** | `ibm_build_geometry` measures the clipped polygons `nd(n)%x/y` produced by `cutcelwu` instead of recomputing the polygon/net intersections independently (§5.1 Lifecycle 4). The cross‑check therefore only checks self‑consistency of `ba`/`wu` with `nd` and cannot detect wrong cut polygons (F1, F3). `cutcelwu` got an IBM‑specific crossing path (k‑d tree crossing count per net link, interior‑vertex test). |
| W3b | Partially implemented | Integrated cut-cell safeguards and IBM union clipping are in place; focused geometry/Cartesian tests pass (31/31), including U31–U35. U32 uses a synthetic virtual-boundary link and verifies its partial aperture plus preservation of legacy `acl`/`dxi`; a model-level open-boundary case is not covered. U34 verifies that sliver and near-full cells remain cut and receive the expected Perot weights. U35 reads two polygons from one `.pol` file and verifies that the multipart crossing search flags both cut cells. c05, c06, c09, c14, c24 and c27 reach successful model initialization, including a two-rank c06 smoke run. U36 and independent geometry-verifier coverage remain. |
| W4 | Implemented (weights; spike investigation open) | `ibm_set_perot_weights` overrides `wcx1/wcy1/wcx2/wcy2` on cut-cell sides with `±(x_f − c)·l_f/A_w` using geometric wet area (see §M3); sign convention matches `setlinktocenterweights`. Raised continuity area is not used to scale reconstructed velocity. The prior floored-area change was reverted by user decision on 2026-12-16; investigate c36 bank-side velocity spikes independently. `PerotWeightUpdate` rejected. Unsupported tangential-correction/projection settings are now rejected (F5); the algorithms are not implemented. Model-level U27 not done. |
| W4b | Implemented | `dxi_wet` used in `furu` `gdxi`; `acl_wet` in the `advec` `kmx = 0` `volu`/`advel` weighting; wet bed by LSQ fit from uncut wet neighbours within two link hops, applied before `setbobs` in `flow_geominit` and again after restart (F9). Hooks use per-link `allocated`/`size` checks instead of a precomputed override array (F11). |
| W5 | Not started | No `.dia` report (`ncut`, `nfloored`, `min_area_frac`, `area_deficit`, `ndegenerate` are computed but never written; only `nclipped_dn` is warned), no `Wrimap_immersed_boundary`, no timer, no `irov` warning. |
| W6 | Inputs generated, **not fully validated** | `f600_ibm/doc/generate_cases.py` produces c01–c33 (input + doc); annulus input pointers are committed locally, not pushed. c06 has a direct MPI smoke run; `verify_metrics.py`, references and TestBench XML are still missing. |
| W7–W9 | Not started | As planned. |

**Progress update (2026-10-31):** The c06 two-rank 0.05-hour PETSc run completes after inactive
(`kfs = 0`) cells are assigned a unit diagonal while retaining their zero right-hand side. The
previous PETSc failure was caused by these all-zero rows, not by nonfinite active-cell diagonals.
The rebuilt run exited successfully with no divergence/error/nonfinite log markers; `mesh2d_s1`,
`mesh2d_ucx`, and `mesh2d_ucy` are finite in both rank-local and combined map outputs. This is a
direct smoke run, not the planned geometry verifier or formal U36 assertion.

**Progress update (IBM union clipping):** IBM cut-cell geometry now subtracts multiple solid
polygons sequentially to form the wet union. Mapped link apertures start from their full widths and
are intersected across adjacent cells, so a solid neighbor cannot reopen a face; the legacy
`lnn == 0` cleanup is bypassed for the IBM union path. A regression test covers a closed link next
to a solid cell. The annulus generator now slightly overlaps adjacent outer wedges on the solid
side, pads the removed opening by half a cell diagonal, and places probes inside the retained wet
arc to avoid artificial seams and edge probes.

Focused geometry/Cartesian tests pass 30/30. U31 exercises a slope-43/80 bank through a net node
on a 2×2 mesh: the cut-cell areas and all mapped internal-face apertures match analytic values, and
the cell touched only at that node remains uncut. U32 adds a synthetic virtual-boundary link to the
same fixture and verifies its partial wet-face fraction while retaining the legacy `acl` and `dxi`;
the fixture does not configure a model-level open boundary. U34 confirms that 0.0005 and 0.9995 area
fractions remain cut at a 1e-3 Cartesian tolerance and that both cells receive the expected Perot
weights. U35 reads two dmiss-separated polygon blocks from one `.pol` file, calls the IBM cut-marking
path with both blocks present, and verifies that each intersected cell is flagged. U33 exercises IBM union clipping on a two-cell
network: two solid polygons meet at a corner, the cut cell retains exactly 36 m², its neighbor
remains uncut, and the shared face aperture is 6 m. Short runs reached successful initialization for
c05, c06 (two MPI ranks), c09, c14, c24 and c27. The c27 dx=1 m run was stopped after successful
initialization because its time loop continued for several minutes; it is not a completed 0.05-hour
simulation. The generator's `--force` path now removes stale numbered `solid_*.pol` files without
deleting unrelated files; all annulus polygon lists were checked against their physical inputs.
Six cut-cell/IBM annulus pointers were restaged and committed locally after the cleanup; no DVC data
was pushed. `verify_metrics.py` and formal U36 coverage remain outstanding, so Checkpoint C3 is
not complete.

Unit tests present: `test_ibm_cartesian` (U1–U8), `test_ibm_geometry` (U9–U13, U15, U16, U28,
U29, U31–U35, Cutcelllist validation), `test_ibm_momentum` (U25, U27) and the IBM MDU round trip (U23).
They exercise the pure routines of `m_immersed_boundary` on hand‑made polygons. U31 drives
`cutcelwu(4)` followed by union clipping on an in-memory mesh; U32 exercises the virtual-boundary
metric path with a synthetic boundary endpoint, and U33 directly exercises `cutcelwu_ibm_union`.
U35 parses a multipart `.pol` file and exercises `cutcelwu(4)` with both polygons present.
**No test yet exercises the complete `cutcell_list` → `cutcelwu(4/5)` →
`ibm_build_geometry` path**, which is where F1–F3 occur. Still missing: U14 as a `cutcelwu` case,
U17–U22, U24, U26, U30, and U36 (§7.1).

**Progress update (2026‑11‑09, c05 re‑run):** The F1 failure no longer reproduces. The Debug
`dflowfm-cli` target was rebuilt from the current tree (`cmake --build build_dflowfm_debug --target
dflowfm-cli`) and c05 was run in a scratch copy of `input/` with `OMP_NUM_THREADS=1`. It completes the
8‑hour simulation with exit code 0, with no "could not be recovered" or "adjacent to a solid cell"
messages (F2 is not reproduced either), and with finite `mesh2d_s1`, `mesh2d_ucx` and `mesh2d_ucy`.
The `dflowfmoutput/…dia` in `c05…/input_work` is from 2026‑11‑02 and predates the last change to
`m_immersed_boundary.f90`, so it is not evidence for the current code. The c05 result is a smoke run
only; it is not a metric check, and `verify_metrics.py` is still missing.

**Findings** (severity: B = blocks running the cases; H = high; M = medium; L = low).

| ID | Sev. | Finding | Evidence | Integrated in |
|---|---|---|---|---|
| F1 | B | **Polygon through a net node drops faces from cut polygons.** In the IBM branch of `cutcelwu` (`K/dflowfm_kernel/prepost/cutcelwu.f90`, IBM crossing block in the `n12 ≥ 4` loop) a k‑d tree crossing at a link *end point* sets `ja = 1`. When both link nodes are outside the polygon (`kc ≠ 1`), the `n12 = 5` branch adds no vertices, so the cut polygon of the cell loses that face while `wu` stays full. `ibm_build_geometry` then fails with "wet link face could not be recovered from the cut‑cell polygon". The legacy path only calls `crosslinkpoly` when a node has `kc = 1` and does not have this problem. | c05 fails at link 4960. All oblique channel layouts hit it: the banks `y = 60 + 0.5375 x` and `y = 560 + 0.5375 x` pass exactly through nodes (400, 275), (2400, 1350), (400, 775), (2400, 1850) at dx = 25 m; 2–6 node contacts in c05, c06, c18, c21. | §5.1 degenerate cases; W3b; U31; §7.2 item 5 |
| F2 | B | **Open‑boundary links next to cut cells are rejected.** `ibm_state%cell_class` is sized `ndx` and defaults to 2 (solid). For a boundary link `ln(1, L)` is the virtual boundary node, so `ibm_set_wet_link_metrics` raises "active IBM cut link is adjacent to a solid cell" for every wet boundary link of a cut cell. | Code trace (`m_immersed_boundary.f90`, `ibm_set_wet_link_metrics`; `ba(ln(1,L)) = ba(ln(2,L))` in `flow_geominit.f90` confirms the convention). c05 hits this as soon as F1 is fixed (banks cross both open boundaries). | §5.1; W3b; U32 |
| F3 | B | **Legacy per-polygon clipping can lose earlier cuts.** The non-IBM `cutcell_list` path processes polygons one at a time and `cutcelwu(5)` rebuilds each cut polygon from the full cell, so a cell cut by two polygons can keep only the last cut; cells straddling shared polygon edges can also survive inside the solid. The IBM union path now subtracts polygons sequentially and reconciles apertures across adjacent cells. | A scratch run of the earlier c08 annulus geometry found **97 active cells entirely inside the solid** and 112 cells with area fractions more than 0.1 off the true wet fraction. The generator and IBM path have since changed; formal integrated geometry verification is still needed, and the legacy non-IBM path remains a separate concern. | §5.1; W3b; U33; §7.2 items 5–6 |
| F4 | B | **`BedlevType = 1` requires `Conveyance2D ≤ 0`.** The FM default `Conveyance2D = 1` makes `flow_geominit` call `qnerror('bed-level type and conveyance type do not match')`. The generated MDUs do not set it. | c02 stops at initialisation with that message. | §5.5; W1; §7.2 item 4 |
| F5 | H | `ImmersedBoundaryTangentialCorrection = 1` and `ImmersedBoundaryProjection = 1` are accepted but not implemented; `ImmersedBoundarySmallEdgeFrac` only sets a flag. | c15 would run identically to c14 without any message. | §5.5; W1 |
| F6 | H | The `jsferic` check in `readMDUFile` runs before `loadNetwork`, so it always passes. A regular lat/lon mesh passes the lattice test. | `readMDUFile` is called before `loadNetwork` in `loadModel`. | §5.5; W2; U24 |
| F7 | M | Cell classification uses `area_tolerance = max(1e‑12, ImmersedBoundaryCartesianTol)`. Cells with `area_frac ≤ tol` become class 2 although `cutcelwu` keeps them active with a floored `ba`; their wet links then fail with "adjacent to a solid cell". Cells with `area_frac ≥ 1 − tol` keep the legacy cut‑cell weights. | Code trace (`ibm_build_geometry`). With `CartesianTol` up to 1e‑3 this is reachable. | §5.1; W3b; U34 |
| F8 | M | Cells that only touch the polygon at a node are flagged `kfs = 1` by `cutcelwu(4)` and get the legacy normalised `wcxy` weights, but are class 0, so the IBM Perot override never reaches them. | Code trace (`setlinktocenterweights.f90`, `kfs` branch). | §5.1; W3b |
| F9 | M | Map restart re‑applies the wet‑bed fit, which would overwrite morphologically evolved `bl` of cut cells (§5.3 M2 forbids this). Idempotent for pure hydrodynamics. | `load_restart_file` → `update_ibm_wet_bed_after_restart`. | §9 Restart row; W4b |
| F10 | M | The original MPI/ghost-layer risk is addressed in code: grid spacing/origin are reduced across ranks, wet-bed fitting is owner-only, and ghost geometry is synchronized. The two-rank c06 0.05-hour smoke run now passes with finite flow fields; formal U36 owner/ghost equivalence assertions remain. | `flow_geominit` MPI reductions and wet-bed synchronization; c06 direct run after the PETSc inactive-row fix. | §5.6; W3b; U36 |
| F11 | L | Hot‑loop hooks in `furu`/`advec` do `allocated`/`size`/index checks per link inside OpenMP loops. Results with IBM off are unchanged, but the overhead is unmeasured. | Diff of `furu.f90`, `advec.f90`. | W4b; Stage 0 |
| F12 | L | The IBM error message in `cutcelwu` says "a cut cell has no active grid node" but counts nodes with `kc = 1`, i.e. *inside* the polygon (solid). The `cycle` after `mess(LEVEL_ERROR)` is unreachable because `threshold_abort = LEVEL_ERROR` aborts. | Code trace. | W3b |
| F13 | L | Originally, `ibm_find_crossed_links` closed the polygon with `xpl(1)` and assumed one polygon per `.pol` file. It now walks each `dmiss`-delimited polygon and closes/searches each independently. | U35 reads two polygon blocks from one `.pol` file and confirms both cut cells are flagged. | Resolved in W3b; U35 |
| F14 | L | The full `fm-suite` build fails in the unrelated `preC-SUMO` test target (`undefined symbol …basic_stringstream…str`); D‑Flow FM targets build. | Build log, 2026‑10‑30. | §11 |

---

## 2. Verified current architecture

### 2.1 Variable locations and discrete equations [V]

On a Cartesian FM mesh:

- Cell centre `xz/yz` = circumcentre = centroid of each square.
- Link `L` connects `ln(1,L) → ln(2,L)`.
- `csu/snu` give the link normal in that positive direction (from `normalin`), so x‑faces have
  `|csu| = 1` and y‑faces `|snu| = 1`. These are the D3D4 u‑ and v‑points.
- There is no tangential velocity on links. Tangential information exists only through the
  cell‑centre reconstruction (`ucx`, `ucy`).

Momentum, per 2D link (`furu.f90:147‑204`):

```
cu = g·dxi(L)·teta(L)
du = u0/Δt − adve(L) + g·dxi(L)·slopec − (1−teta)·g·dxi·(s0(k2)−s0(k1))
fu = cu / (1/Δt + advi + frL),   ru = du / (1/Δt + advi + frL)
u1(L) = ru(L) − fu(L)·(s1(k2) − s1(k1))                        (u1q1.f90:80‑102)
```

Continuity, 2D (`s1ini.f90:333‑346`, `s1nod.f90:107‑171`, `volsur.f90:24‑25`):

```
bb(k) += teta·au·fu ;  ccr(Lv2(L)) −= teta·au·fu ;  dd(k) ∓= teta·au·ru + (1−teta)·au·u0
bbr(n) = bb(n) + a1(n)/Δt ;  ddr(n) = dd(n) + a1(n)/Δt·s0(n) ;  a1(n) = ba(n), vol1 = ba·h
```

Only links with `hu(L) > 0` enter the system, so a face that does not exist (or has `wu = 0`)
carries exactly zero flux.

### 2.2 Path / module / symbol / evidence table

| Area | Path:line | Symbol | Verified fact |
|---|---|---|---|
| Net (mesh) | `src/utils_lgpl/gridgeom/packages/gridgeom/src/network_data.f90:56` | `network_data` | `xk, yk, kn, netcell(n)%nod/%lin, lnn, lne, nump, numl`. |
| Flow geometry | `K/dflowfm_data/m_flowgeom.f90:104‑165,226` | `nd, kfs, bai, ln, lncn, kcu, dx, wu, acl, csu, xu, wcx1, walls` | Flow cells/links and metrics. `ln(2,lnx)`; `lncn` = net corner nodes of a link. |
| Cell centres/areas | `src/utils_lgpl/gridgeom/packages/gridgeom/src/generalmodules.f90:293‑297` | `xz, yz, ba` | Shared with gridgeom. |
| Flow state | `K/dflowfm_data/m_flow.f90:152‑157,183,265‑289,349‑350` | `s1, a1, vol1, ucx, u1, q1, au, adve, hu, suu, fu, ru` | Locations as in §2.1. |
| Geometry init | `K/dflowfm_kernel/prepost/flow_geominit.f90:274,277,292,297,403,975‑995,1119,1126,1165,1225‑1309,1311,1314` | `flow_geominit` | Order: dry points → `cutcell_list(6,1)` → thin dams → `cosphiunetcheck(1)` → `getcellsurface` → `wu` (+ `update_ghosts(ITYPE_U)`) → `cutcell_list(4,2)` (flag cut cells in `kfs`) → corner weights → `cutcell_list(5,3)` (`wu`/`ba` cut) → walls → `setwallorientations` → `setlinktocenterweights`. |
| Cut cells | `K/dflowfm_kernel/prepost/cutcell_list.f90` | `cutcell_list(n12,jamasks)` | Reads `md_cutcelllist` (a list of `.pol` files) with `oldfil`/`reapol`; k‑d tree on net nodes; stores per‑link intersection masks when `jamasks = 1`. |
| Cut cells | `K/dflowfm_kernel/prepost/cutcelwu.f90:300‑420` | `cutcelwu(n12,…)` | `KC(k) = 1` ⇔ net node inside polygon (**solid**). In mode 5, a cut edge gets `wu` = distance from intersection to the outside node; all‑inside edges get `wu = 0`; `ba = max(polygon area, Baorgfracmin·ba)`, then `max(ba, BAMIN)`; `nd(n)%x/y` is replaced by the active polygon. Mode 6 closes links (`lnn < 0`). `xz/yz` are **not** moved. |
| Cut‑cell weights | `K/dflowfm_kernel/prepost/setlinktocenterweights.f90:64‑97,141‑168` | `wcx1/wcy1/…`, `wcxy` | Perot weight = `csu·acl·wu·dx` (uncut centre‑to‑face distance). Normal cells: × `bai`. Cut cells (`kfs = 1`): ÷ `wcxy` = Σ\|weights\|, not the wet area. |
| Link weights | `flow_geominit.f90:1057‑1065` | `acl(L)` | `acl = dxn1e/(dxn1e+dxn2e)` from distances of the **uncut** centres `xz` to the net link. Computed before `cutcell_list(5,3)`. |
| Bed levels | `K/dflowfm_kernel/prepost/setbobs.f90:39‑152`; MDU description of `BedlevType` (e.g. `tt3.mdu` in `e02_f004_c080`) | `setbobs`, `ibedlevtyp`, `bob`, `bl` | `BedlevType = 1` (`BEDLEV_TYPE_WATERLEVEL`): `bl` is delivered at cell centres (tiles at `xz,yz`, e.g. via an `[Initial] quantity = bedlevel` block); `setbobs` only fills missing values; `bob = max(bl(k1), bl(k2))`. Types 3–6 derive `bob`/`bl` from net‑node `zk` (including nodes inside the solid). Example type‑1 case: `e02_dflowfm/f040_subsidence/c01_uniform_ibed_1`. |
| Advection (default) | `K/dflowfm_kernel/compute/advec.f90:192‑203,397‑425` | `advec`, `uqcx/uqcy`, `sqa`, `volu` | `iadvec = 33`: per cell `uqc = Σ_faces qa·ucxu` (telescoping face fluxes), link term `(acl·qu1 + (1−acl)·qu2)/volu` with `volu = acl·vol1(k1) + (1−acl)·vol1(k2)`. No flux through a non‑existent face. |
| Pressure term | `K/dflowfm_kernel/compute/furu.f90:147‑157` | `gdxi = ag·dxi(L)` | Enters `fu` (implicit part, hence the matrix via `s1ini`) and `du` (explicit part). |
| Small cells | `K/dflowfm_data/m_flow.f90:336‑337`; `m_flowgeom.f90:310`; `unstruc_model.f90:1119‑1120` | `numlimdt_baorg`, `baorgfracmin` (default 0), `bamin = 1e‑6` | `[numerics] Numlimdt_baorg`, `Baorgfracmin`. |
| Walls | `flow_geominit.f90:1225‑1309`; `K/dflowfm_kernel/compute/setumod.f90:540‑667` | `walls(17,nw)`, `irov` | Walls exist **only** for net links with `lne2ln(L) < 0`. `irov`: 0 free slip (no stress), 1 partial slip (`wall_ks`), 2 no slip; stress added into `suu`, then `adve −= suu`. |
| Slip input | `K/dflowfm_data/unstruc_model.f90:1239‑1241,3454`; `m_flowparameters.f90:220,825` | `irov` (default 0), `wall_ks` | `[physics]` keywords. |
| Timestep | `K/dflowfm_kernel/main/flow_run_single_timestep.f90:68‑90` | `flow_run_single_timestep` | `select case (flow_solver)`: `FLOW_SOLVER_FM → step_reduce_hydro`; `FLOW_SOLVER_SRE → SOFLOW_wrap`. |
| Solver choice | `K/dflowfm_data/m_flowparameters.f90:412‑415`; `unstruc_model.f90:1140‑1142` | `flow_solver`, `[numerics] FlowSolver` | `generic1d2d3d` = FM. |
| Step | `K/dflowfm_kernel/compute/step_reduce_hydro.f90:112‑322` | `step_reduce_hydro` | `furu → volsur → s1ini → pack_matrix → s1nod → solve_matrix → update_ghosts(ITYPE_SALL,s1) → poshcheck → setkfs → volsur` (nonlinear loop). |
| Step init | `K/dflowfm_kernel/compute/flow_initimestep.f90:109‑240` | `flow_initimestep` | `setdt → … → setau → setumod → … → setcfuhi → … → advecdriver`. |
| Reconstruction | `setumod.f90:115,126`; `advecdriver.f90:82`; `prepost/flow_flowinit.f90:951` | `setucxucyucxuucyunew` | Perot reconstruction of `ucx/ucy` (and link advection velocities). Least‑squares alternative `reconst2nd` in `compute/setucxcuy_leastsquare.f90`. |
| Advection | `compute/advec.f90:52`; `compute/sethigherorderadvectionvelocities.f90:44`; `m_flowparameters.f90:678` | `advec`, `iadvec = 33` (default) | Explicit; θ‑blended in `advecdriver`. |
| θ | `m_flowparameters.f90:305,874`; `flow_geominit.f90:945‑953` | `teta0` = 0.55 | Semi‑implicit water‑level gradient only. |
| Linear solver | `K/dflowfm_utils/solve_guus.F90`; `solve_petsc.F90`; `unstruc_model.f90:967‑984` | `solve_matrix`, `Icgsolver` | Global unstructured system for `s1` (5‑point stencil on Cartesian meshes). |
| CFL | `compute/setdtorg.f90:129‑135` | `dtsc = cflmx·vol1/squ` | Excludes MPI ghost cells and dry cells. |
| Orthogonality | `prepost/cosphiunetcheck.f90:39`; `unstruc_model.f90:699` | `cosphiunetcheck`, `Cosphiutrsh` | Only orthogonality is checked; **no Cartesian/structured flag exists** (searched `isCartesian`, `cartesian`, curvilinear markers). |
| Polygons | `prepost/pol_to_cellmask.F90:31`; `prepost/m_cellmask_from_polygon_set.f90:31`; `src/utils_lgpl/deltares_common/packages/deltares_common/src/geometry_module.f90` | `pol_to_cellmask`, `dbpinpol`, `pinpok_*`, `dbdistance`, `normalin`, `dlinedis` | Reusable geometry utilities. |
| MDU read/write | `unstruc_model.f90:640‑663` (read), `2699‑2797` (write); `readMDUFile` at 467 | `prop_get/prop_set`, `md_cutcelllist` | Pattern for file and numeric keywords. Errors use `mess(LEVEL_ERROR,…)` (e.g. 1008‑1014); warnings `LEVEL_WARN` (1632‑1650). |
| Model init | `prepost/flow_modelinit.F90:216‑245,409‑410` | `flow_modelinit` | Serial: `flow_geominit(0)`. MPI: `flow_geominit(1)` → `partition_init_1D2D` → `update_geom(1)` → `flow_geominit(2)` → `update_geom(2)`. Then `flow_flowinit`. |
| MPI | `K/dflowfm_data/partition.F90:124‑140,447‑448,2323‑2363,3313` | `ITYPE_S/U/Sall`, `numlay_cellbased = 4`, `update_ghosts`, `reduce_sum` | Four cell‑based ghost layers. Ghost cells excluded from CFL and mass balance (`is_ghost_node`, `s1ini.f90:325`). |
| Output | `K/dflowfm_io/unstruc_netcdf.f90:3993‑4140,13132‑13162`; `unstruc_netcdf_data.f90:131‑475`; `unstruc_model.f90:2130‑2132` | `unc_def_var_map`, `t_unc_mapids`, `map_write_settings%…` | Optional map variables are switched with `[output] Wrimap_*`. |
| Restart | `K/dflowfm_io/wrirst.f90:69`; `read_restart_from_map.f90:44‑49` | `unc_write_rst_filepointer`, `unc_read_map_or_rst` | Restart holds state only; derived geometry is rebuilt at init. |
| Balance | `K/dflowfm_data/m_flow.f90:461‑663`; `fm_statistical_output.f90:779‑851` | `voltot`, `Wrihis_balance` | Water‑balance totals (including volume error) on the his file. |
| Build | `src/engines_gpl/dflowfm/packages/dflowfm_kernel/CMakeLists.txt:26‑64,284` | `get_fortran_source_files(...)` | Directory globbing per folder ⇒ new `.f90` in `prepost/`, `compute/` or `dflowfm_data/` is picked up without CMake edits. |
| Unit tests (kernel) | `src/engines_gpl/dflowfm/packages/dflowfm_kernel/test/CMakeLists.txt:14‑63`; `src/third_party_open/f90tw/f90tw-main/f90tw/CMakeLists.txt:95,166` | `f90twtest(test_dflowfm_kernel_gtest …)` | Fortran tests via f90tw/GoogleTest (`!$f90tw TESTCODE(TEST, suite, name, …)`, `use assertions_gtest`). Each file must be added to **both** `F90FILES` and `F2HFILES`; registered with `gtest_discover_tests` (CTest name `suite.name`). Geometry example: `test/src/test_pol_to_cellmask.f90`. |
| Unit tests (ftnunit) | `src/test/engines_gpl/dflowfm/packages/dflowfm_kernel/CMakeLists.txt`; `doc/unit-testing.md:1‑8,236‑350` | `dflowfm_kernel_test` | Older ftnunit target, run from the install folder. **Not** recommended for new tests. |
| C# tests | `src/engines_gpl/dflowfm/tests/DFlowFMTests/DFlowFmTests.cs` | NUnit | API tests only; not a harness for this work. |
| `test/unit_test` | `test/unit_test` | ftnunit | WAQ/utility tests only; no FM. |
| TestBench | `test/deltares_testbench/configs/dimr/dimr_dflowfm_lnx64.xml:202`; `configs/include/dimr_dflowfm_parallel.xml:488‑515`; `HOW_TO_DVC.md:61‑126` | `<testCase … ref="dimr">`, `<path version="DVC">` | Regression against reference NetCDF (`toleranceAbsolute`/`toleranceRelative`). Case data lives in DVC/MinIO; `data/cases` holds only `.dvc` files in git. |
| FM cut‑cell tests | `configs/include/delft3d4_sp_cases*.xml` | — | Only **Delft3D 4** cut‑cell cases exist (`e01_d3dflow/f15_cutcells`, `f52 … Cutcells_2DH`). **No FM `Cutcelllist` TestBench case found.** Closest FM template: `e02_dflowfm/f004_bottomfriction/c080_chezy_uniform`. |
| User documentation | repository‑wide search for `Cutcelllist`/`ThinDamFile` in `.md/.tex/.xml/.json` | — | Not found. MDU keyword documentation in‑repo is the description string passed to `prop_set` in `writeMDUFilepointer`. The user manual is an external PDF. |

Searched and not found: `isCartesian` or any structured‑origin flag; an FM periodic boundary
(not searched exhaustively — see W0); any existing IBM, ghost‑cell or image‑point code.

---

### 2.3 IBM topology as implemented [V]

The IBM changes the cell and link topology once, at start-up, and the time loop does not change it. Facts below were checked in code on `all/poc/UNST-10481_IBM_bank_erosion`. Proposals are labelled as such.

Start-up order inside `flow_geominit` (IBM on):

| Step | Call | Path:line | Effect |
|---|---|---|---|
| 1 | `ibm_check_cartesian` | `prepost/flow_geominit.f90:350` | Stops the run if the lattice is not axis-aligned, uniform and node-aligned (Section 3 of the memo). |
| 2 | Save full metrics | `prepost/flow_geominit.f90:506, 1097, 1199` | Reference `ba`, widths and link metrics for the storage floor and the merge criterion. |
| 3 | `cutcell_list(4, 2)` | `prepost/flow_geominit.f90:1221` | Flags cut cells in `kfs`. |
| 4 | `cutcell_list(5, 3)` | `prepost/flow_geominit.f90:1267`; `prepost/cutcell_list.f90:161-162` | With the IBM on, calls `cutcelwu_ibm_union`, which calls `cutcelwu_merge_small_cells` (`prepost/cutcelwu.f90:1348`). |
| 5 | `ibm_build_geometry` | `prepost/flow_geominit.f90:1363` | Cut-cell geometry, built on the merged topology. |
| 6 | `ibm_set_wet_bed` | `prepost/flow_geominit.f90:1420-1426` | Plane fit of the wet bed (Section 5 of the memo). |
| 7 | `ibm_set_perot_weights` | `prepost/flow_geominit.f90:1570` | Perot weights on the wet geometry. |

Small-cell merge:

- Selection, `ibm_select_small_cell_merges` (`dflowfm_kernel/prepost/m_immersed_boundary.f90:123-197`). A source S is a flow cell with `kfs = 1` and `A_wet <= f_merge * A_full`. S is blocked if it touches another source or has a non-2D link. The target T is the neighbour with `kfs = 1` across the narrowest wet link. A source cannot be a target, so chains of merges cannot form.
- Apply, `cutcelwu_apply_small_cell_merges` (`prepost/cutcelwu.f90:1197-1255`). Each live link of S is rewired to T and keeps the geometry of the original S-X link. The internal S-T link gets `wu = 0`. S gets `ba = bai = 0`, `kfs = 0` and an empty `nd`. The wet polygon of T becomes the union of both polygons (`ibm_merged_wet_polygon`), and `ba(T) = max(area, baorgfracmin * ba_full, bamin)`.
- Storage of S is not transferred to T. This gives an area bias that is a review point.
- Rewiring is exact only if S and T share a centre line, as in c05. Otherwise the rewired links are an approximation.
- No cell or link indices change, so the state arrays `s1`, `u1` and `q1` are not remapped.

Lifecycle:

- `flow_modelinit` calls `flow_geominit` before `flow_flowinit` (`prepost/flow_modelinit.F90:216-245, 413`). The topology is therefore rebuilt at every start-up, including a restart.
- On restart, `update_ibm_wet_bed_after_restart` (`prepost/flow_flowinit.f90:978-1005`) re-applies only the wet-bed fit. Merge decisions are not stored in restart data.
- The other `cutcell_list` calls use `n12` = 0, 2, 4 or 6 and do not run the merge (`prepost/choices.f90:504, 508`; `prepost/delete_drypoints_from_netgeom.f90:146`; `prepost/flow_geominit.f90:304, 1221`). The time loop calls none of them.

Consequence (historical, static banks): the cut-cell set is fixed during a run. Superseded for the bank-retreat prototype (§9.3): the prototype reclips the cut cells during a run on each accepted bank move. Under §9.3.1 the merge set is also re-selected on each accepted move (S4). Remaining open question: the topology is not restored between moves (§9.3.1 S1–S2).

Proposed (not implemented) [R]:

- Define the topology as a pure function of the geometry and the bank position, so it can be rebuilt at any time. The rebuild must also redo the wet-bed fit, the Perot weights and the merge decisions.
- Keep the full-cell metrics unchanged, so that a merge can be undone before a rebuild.
- Remap `s1`, `u1` and `q1` by cell and link identity whenever the index or the activity of a cell or link changes.

---

## 3. Requirements, assumptions, explicit non‑goals

**Functional requirements**

1. Opt‑in only: `ImmersedBoundary = 0` (the default) must give bit‑identical results to current
   code for every existing model, including models that use `Cutcelllist`.
2. A static, planar 2D polygonal bank (solid = inside polygon, same convention as `Cutcelllist`).
3. IBM is allowed only on a proven Cartesian mesh (§5.5). Other meshes get a fatal error that
   states the failed criterion; there is never a silent fallback.
4. Impermeability at the immersed boundary: no flux through the solid part of cut cells.
   Free‑slip tangential condition.
5. Momentum terms on and next to cut cells use wet geometry: a pressure gradient consistent with
   `s1` at wet centroids, wet bed levels, wet control volumes, and a wall‑consistent cell‑centre
   reconstruction. No spurious tangential force at the bank (§5.3).
6. Mass conservation with respect to the discrete cell areas actually used (`ba`), with the
   floor‑induced area deviation reported.
7. Serial and MPI runs give consistent IBM metadata.
8. Diagnostics: class counts, minimum area fraction, floored cells, Cartesian‑check result, and
   per‑cell map fields.
9. Unit, regression and analytical‑verification tests (§7).

**Assumptions to verify in spike W0** [A]

- A1: Fully solid cells (all links closed by `cutcell_list(6,1)`) disappear as flow nodes, so no
  `s1`/`ucx` exists there. This decides whether ghost values need separate storage
  (the design assumes yes, §5.1).
- A2: In 2D, `iadvec = 33` reads only the cell‑centre velocities of `k1`/`k2` and of cells across
  *open* faces. `sethigherorderadvectionvelocities` may read second neighbours; establish which
  stencils reach solid cells.
- A3: `cutcell_list` produces identical `wu`/`ba` for MPI ghost cells and owned cells (it runs per
  partition on local coordinates).
- A4: The `flow_geominit(iphase)` semantics: the IBM build must run once, in the final phase.
- A5: Whether TestBench can assert an *expected failure* (non‑zero exit) of a model run.
- A6: Whether FM supports a periodic or "copy‑inflow" boundary (needed for the paper's 3D/annular
  periodic set‑ups).
- A7: The exact names of the his‑file water‑balance variables produced by `Wrihis_balance`.
- A8: The pattern for adding an optional map variable, including any generated source
  (`unc_put_var_map_output`, `CMakeLists.txt` comment at line 279).
- A9: Whether `setucxucyucxuucyunew` builds `ucx/ucy`, `ucxq/ucyq` and the advection velocities
  `ucxu/ucyu` from the same `wcx1…` weights, so that M3 propagates to all of them.
- A10: For `BedlevType = 1`, the initialisation order of the `bedlevel` initial field (interpolated
  at `xz`) relative to `setbobs` (`flow_flowinit.f90:934`), and all later `setbobs`/`bl` updates
  (morphology, `bathyupdate`). This places the M2 hook (re‑evaluate `bl` of cut cells at the
  wet centroid, before `bob = max(bl)` is formed).
- A11: Other users of `gdxi`/`dxi` in the momentum path that M1 must also cover. Known ones:
  `advecdriver.f90:76` (start‑up explicit step), `u1q1`, structures, fixed weirs, `iadvec`
  branches other than 33.

**Explicit non‑goals (POC)**

- Bank erosion, a moving or time‑dependent boundary, morphology coupling.
- 3D (`kmx > 0`), spherical coordinates, 1D/1D2D networks, the SRE solver, `Nonlin2D`
  volume tables.
- Rotated, non‑uniform rectilinear or curvilinear grids (rejected; listed as extensions).
- No‑slip or rough immersed walls (design hook only).
- Proven second‑order accuracy (paper HCG2). M1–M4 implement the consistency corrections that
  lead there, but a partially implicit pressure correction (if needed) is out of the POC scope (D8).
- Cell merging for small cut cells.
- A dedicated Cartesian/ADI solver.
- Refactoring of `cutcelwu`/`cutcell_list` beyond what IBM needs.

---

## 4. Alternatives considered and decision matrix

| Criterion | S1: change unstructured flux/continuity formulation with embedded geometry | **S2: IBM geometry layer + narrow momentum hooks, current solver** | S3: dedicated Cartesian (ADI‑like) solver |
|---|---|---|---|
| Conservation | Exact if done right, but continuity code needs new logic | Exact w.r.t. `ba`/`wu` — reuses verified `cutcelwu` path and unchanged `s1ini`/`s1nod` | Exact (paper) |
| Near‑bank accuracy | Same potential as S2 | With M1–M3: consistent normal pressure gradient and wall‑consistent reconstruction; tangential gradient correction (M1 step 2) is explicit and needs a stability study. First order is expected near banks until M1 step 2 is proven. | 2nd order (paper HCG2) |
| Stability | Explicit CFL with small `vol1` | Same; mitigated by `Baorgfracmin` floor (cost: area error) | ADI, Courant up to ~10 (paper) |
| Code size | Large (`s1ini`, `furu`, `volsur`, `setau` all touched) | Medium: 1 new module (~3–4 kLOC incl. tests), ~10 call sites (`flow_geominit`, `setbobs`, `setlinktocenterweights`, `furu`, `setumod`, `advecdriver`, `advec`, `flow_flowinit`). Continuity and matrix assembly untouched. | Very large (new solver, I/O, MPI, BCs) |
| Performance | Neutral | O(N_cut) per step, negligible | Potentially faster, but not reusable |
| MPI | Hard (matrix changes) | Geometry local + existing 4 ghost layers | New partitioning logic |
| Backward compatibility | High risk | Opt‑in; default path untouched | Isolated |
| Testability | Hard to isolate | Pure geometry routines unit‑testable; 4‑variant regression isolates the IBM effect | Hard, long lead time |
| Fit to future moving bank | Medium | Good: geometry rebuild is one routine | Good |

**Decision [R]:** solver option S2 now (not the §9.3.1 step S2). Solver option S3 stays the long‑term option, reached through the existing
`select case (flow_solver)` in `flow_run_single_timestep.f90:70`, if S2 accuracy or Δt limits prove
insufficient. Solver option S1 is rejected: the needed cut‑cell continuity already exists.

---

## 5. Detailed POC design

### 5.1 Geometry lifecycle and data structures

New file `K/dflowfm_kernel/prepost/m_immersed_boundary.f90` (picked up by globbing) [R]. It uses
`implicit none(type, external)`, is `private` by default, uses `dp`, has Doxygen comments, and
follows `.github/instructions/fortran.instructions.md`. Geometry kernels are **pure procedures on
explicit arrays** so they can be unit‑tested without initialising a model.

```fortran
type t_ibm_cartesian        ! result of the Cartesian check
   logical       :: is_cartesian
   real(dp)      :: x0, y0, dx, dy          ! lattice origin and spacing
   real(dp)      :: max_dev                 ! max relative deviation found
   character(256):: reason                  ! failed criterion, empty if OK
end type

type t_ibm_cut_cell         ! one per cut flow cell k
   integer  :: k                            ! flow node
   real(dp) :: area_frac                    ! geometric active area / full area (before floor)
   real(dp) :: ba_used                      ! ba after Baorgfracmin/BAMIN floor (= ba(k))
   real(dp) :: xbi(2), ybi(2)               ! segment end points (BI segment)
   real(dp) :: xc, yc                       ! centroid of active polygon
   real(dp) :: nx, ny                       ! unit normal of segment, pointing INTO fluid
   real(dp) :: seg_len
   integer  :: nseg                         ! >1 ⇒ multiple crossings ⇒ flagged degenerate
end type

type t_ibm_ghost            ! one per solid cell centre that some fluid stencil needs
   real(dp) :: xg, yg, xbi, ybi, xip, yip, nx, ny
   integer  :: stencil(4)                   ! flow nodes of bilinear IP stencil (0 = use BI constraint)
   real(dp) :: w(4)                         ! bilinear weights
   real(dp) :: ucx, ucy                     ! ghost values (own storage, see A1)
end type

type t_ibm_cut_link         ! one per flow link with at least one cut neighbour cell (M1/M2/M4)
   integer  :: L
   real(dp) :: edge_frac                    ! wu_cut / wu_full (1 for uncut links next to cut cells)
   real(dp) :: xm, ym                       ! midpoint of the wet part of the face
   real(dp) :: dxi_wet                      ! 1 / ((c2 − c1)·n_L), c = wet centroids (M1 step 1)
   real(dp) :: tvec(2), dt12                ! face tangent and tangential offset (c2 − c1)·t (M1 step 2)
   real(dp) :: acl_wet                      ! wet-geometry left weight (M2)
   real(dp) :: bob_wet(2)                   ! bed levels at the wet-face end points (M2)
   logical  :: small_edge                   ! edge_frac < ImmersedBoundarySmallEdgeFrac (M4)
end type

type t_ibm_state
   logical :: active = .false.
   type(t_ibm_cartesian) :: grid
   integer, allocatable  :: cell_class(:)   ! (ndx) 0 fluid, 1 cut, 2 solid/absent, 3 ghost-referenced
   real(dp), allocatable :: edge_frac(:)    ! (lnx) wu_cut / wu_full
   real(dp), allocatable :: wu_full(:), ba_full(:)   ! kept for future rebuild (moving bank)
   real(dp), allocatable :: acl_full(:), dxi_full(:) ! uncut values, restored when IBM geometry is rebuilt
   type(t_ibm_cut_cell), allocatable :: cut(:)
   type(t_ibm_cut_link), allocatable :: clink(:)
   type(t_ibm_ghost),    allocatable :: ghost(:)
   ! diagnostics
   integer  :: ncut, nghost, nfloored, ndegenerate
   real(dp) :: min_area_frac, area_deficit   ! Σ(ba_used − frac·ba_full)
end type
```

**Lifecycle [R]**

1. **Read** (`readMDUFile`): `ImmersedBoundary`, `ImmersedBoundaryCartesianTol` and
   `ImmersedBoundaryMinAreaFrac`.
2. **Cartesian check** (`ibm_check_cartesian`), on the net, in `flow_geominit` immediately after
   `cosphiunetcheck(1)` (line 297). The net is final at that point. The lattice test still works
   after cells were deleted at lines 274/277.
3. **Save full metrics**: `wu_full = wu` (after line 995) and `ba_full = ba` (after line 403),
   before `cutcell_list(5,3)` at line 1165. These are needed for fractions, diagnostics and a
   future rebuild.
4. **Build** (`ibm_build_geometry`) after `setlinktocenterweights` (line 1314), in the final
   geominit phase only (A4):
   - recompute the polygon/net intersections independently;
   - classify cells;
   - compute fractions, segments, normals, image points and stencils;
   - cross‑check `ba(k)` and `wu(L)` from `cutcelwu`. Allow a relative difference of `1e‑10`, or
     the floor, otherwise raise an error. This catches divergence between the two geometry codes;
   - compute the per‑link metadata `clink` (wet centroids, `dxi_wet`, `acl_wet`, tangential
     offsets, small‑edge flags);
   - compute wet‑polygon Perot weights for cut cells (M3) and **overwrite** `wcx1/wcy1/wcx2/wcy2`
     for the cut‑cell side of those links only.

   Global `dx`, `dxi` and `acl` are **not** overwritten. They are also used by transport,
   diffusion, walls and the Perot weights of neighbouring uncut cells. IBM values are used only at
   the IBM hooks (§5.4). The bed levels (`bob` of cut links, `bl` of cut cells) are overwritten
   **before** `bob` is formed in `setbobs` (`flow_flowinit.f90:934`), because `hu`/`hs` must see the
   wet bed (M2, `BedlevType = 1`).
5. **Every time step**: wet‑polygon reconstruction is already in the weights (M3). Added per step:
   - the optional free‑slip projection safeguard (default off);
   - the IBM pressure gradient in `furu` (M1);
   - the small‑edge advection treatment (M4);
   - ghost fill (slice 2).

   Static geometry, no rebuild (rebuild design: §9).
6. **Output**: map fields once (class, fractions, normals) and every map step (normal‑velocity
   residual at segments).
7. **Future**: `ibm_rebuild(polygon)` = restore `wu_full`/`ba_full` → re‑cut → rebuild → remap
   state (§9). The POC keeps this as one entry point but does not call it after init.

**Classification [R]** (on the net, using the nodes `netcell(n)%nod` of each 2D cell):

- **solid**: all 4 corner nodes inside the polygon (`dbpinpol`) and no edge crossing;
- **fluid**: all nodes outside and no edge crossing (catches thin intrusions);
- **cut**: otherwise;
- **ghost**: a solid cell centre that appears in the bilinear stencil or advection stencil of a
  fluid/cut cell (A2).

**Intersections, normals, areas**

- The edge/segment crossing uses the same primitives as `crosslinkpoly`/`crosspoly`.
- The active polygon is obtained by clipping the square with the half‑planes of the polygon edges
  inside the cell (Sutherland–Hodgman on a convex square; the solid region may be non‑convex, but
  per cell it is handled edge by edge).
- `area_frac = A_active / ba_full`; `edge_frac = wu_cut / wu_full`.
- The normal comes from the segment joining the two edge intersections, oriented toward the active
  centroid.

**Image points [P→R]**

- BI = projection of the ghost centre onto the nearest polygon segment.
- IP = 2·BI − GP (so |GP−BI| = |IP−BI|).
- The stencil is the 4 cell centres of the lattice cell that contains the IP. On a Cartesian
  lattice this is an index computation: `i = floor((xip−x0)/dx − ½)`.
- If all 4 stencil cells are fluid or cut: bilinear weights.
- If some are solid: use the paper's BI‑constrained system (8×8 or 6×6, §3.1 "one/two points on
  ghost side") for the 2D velocity vector. Solve with a small dense LU (LAPACK `dgesv` if already
  linked, otherwise a local Gaussian elimination with pivoting) and check the condition number.

**Degenerate cases [R]**

| Case | Handling |
|---|---|
| Polygon vertex / segment through a net node | Snap: if the distance from the node to the polygon is < `tol_snap = 1e‑8·dx`, treat the node as **solid**. This makes the edge fraction exactly 0 or 1. Same rule in IBM and in the cross‑check. **The rule must be applied in `cutcelwu` itself (F1):** a crossing at a link end point is not a crossing, and `kc` of snapped nodes is set before the cut polygons are built. A cell that only touches the polygon at a node is not a cut cell: no `kfs = 1` flag, no legacy normalised weights (F8). |
| Segment collinear with a cell face | Face fully open or fully closed after snapping; the cell is not cut (aligned control case tests this). |
| Very small active area (`area_frac < ImmersedBoundaryMinAreaFrac`, default 0.1) | Floored by the existing `Baorgfracmin` mechanism (IBM sets `Baorgfracmin = ImmersedBoundaryMinAreaFrac` if the user did not). Counted in `nfloored`; `area_deficit` reported. Classification uses its own geometric tolerance (`1e‑12` relative), **not** `ImmersedBoundaryCartesianTol` (F7): every cell that `cutcelwu` keeps active with `0 < area_frac < 1` is class 1. |
| Corner (polygon vertex inside a cell) / multiple crossings in one cell | Allowed if the active region is still one polygon. The normal is the area‑weighted mean of the sub‑segments. `nseg > 1` is flagged. If the active region splits into ≥2 parts (narrow solid spit): error in the POC. |
| Cell cut by more than one polygon, or polygons sharing an edge | **Not supported by `cutcelwu`** (F3): polygons are cut one at a time and the last cut wins; cells straddling a shared edge stay active inside the solid. Either clip all polygons of the `Cutcelllist` together (classify a node as solid if it is inside *any* polygon; build each cut polygon once from the union), or detect it and stop with an error naming the cell. Until then, inputs must use one polygon per connected solid, or overlapping polygons whose overlaps lie entirely inside the solid. |
| Narrow channel (< 2 fluid cells between banks) | IP stencil falls on the opposite bank. Use BI‑constrained interpolation. If still singular, fall back to the nearest fluid cell value and count it in `ndegenerate`. Warn when >0. |
| Insufficient stencil (IP outside local domain) | MPI ghost layers (4) cover IP distances ≤ ~1.5 dx. If the stencil is not local: error naming the cell (do not silently degrade). |
| Boundary near partition edge | Geometry is computed for owned and ghost cells. Ghost‑value fill uses only local data. `ucx/ucy` are already exchanged with `update_ghosts(ITYPE_SALL)`. The wet‑bed fit of a cut cell at the outer edge of the ghost layer may lack neighbours (F10): fit owned cells only and take ghost `bl` from `update_geom(2)`. |
| Polygon crossing an open boundary | Allowed: cut boundary links keep their cut `wu`. Cells adjacent to open boundaries are excluded from ghost stencils (nearest‑fluid fallback). Virtual boundary nodes (`ln(1, L)`, `L > lnxi`) are **not** solid cells (F2): give them the class and wet centroid of the interior cell `ln(2, L)` (mirrored across the boundary face), or skip M1/M2 on boundary links and keep `dxi`/`acl`. |

**Wall condition**: free slip only in the POC. The design keeps `nx, ny, seg_len` and the
wall‑distance per cut cell, which is exactly what the existing `walls(:,nw)` treatment needs
(`setumod.f90:540‑667`). Partial‑slip and no‑slip immersed walls are later implemented by
appending IBM segments as pseudo‑walls (fill `walls(1..17,·)` with `walls(4/5)` = the two
active links nearest to the segment ends). That reuses the existing `irov = 1|2` code instead of
writing a new one.

### 5.2 Equations / discretisation mapping

| Term | Paper (D3D4) | FM POC [R] | Change? |
|---|---|---|---|
| Continuity | Cut‑cell finite volume with active edge length and active area | Identical in structure: `a1 = ba_cut`, `au = wu_cut·hu` via `cutcelwu(5)`. The immersed segment has no link ⇒ zero flux, exact impermeability. | **No code change** (reuse). |
| Small cells | Weighted vertical‑velocity averaging (3D) for cells < 25 %; ADI handles 2D | `Baorgfracmin` floor (existing). The POC accepts the area error and reports it. Cell merging is deferred. | Config only. |
| Pressure gradient | Second‑order extrapolation of ζ from the cut‑cell centroid to the full‑cell centre (App. A); explicit version unstable in the coupled step, so partially implicit | Today: `g·dxi·(s1(k2)−s1(k1))` with `dxi` between **uncut** centres, while `s1` of a cut cell is the wet‑polygon mean ⇒ local gradient error up to O(1) (§5.3). M1 step 1: implicit `dxi_wet` (normal distance of wet centroids). M1 step 2: explicit tangential correction, with a stability study. | **Yes — M1 (step 1 in slice 1, step 2 in slice 2).** |
| Velocity at the active part of the edge | Correction term `v − v_cut` (App. B) | `u1` is the average normal velocity over the wet part of the face (`au·u1` *is* the flux), so App. B has no direct analogue. Its momentum equation must be evaluated at the wet‑face midpoint `xm`, which is what M1/M2 do. | Via M1/M2. |
| Bed/depth at the active edge | Interpolated to the active‑edge centre (Fig. 3c) | `BedlevType = 1` (decided, D7): `bl` at cell centres, `bob = max(bl(k1), bl(k2))`. Today `bl` of a cut cell is sampled at the uncut centre `xz`, which may lie inside the solid (bank top). M2: `bl` of cut cells evaluated at the wet centroid; `bob` then follows from `max(bl)` without node values. | **Yes — M2 (slice 1).** |
| Momentum advection | Ghost points at GPs for stencils; extrapolation on edges < 50 % wet (Fig. 3d) | `iadvec = 33` face‑flux form: zero flux through the segment (no face). The link control volume `volu` and the `acl` weighting use uncut `acl` ⇒ M2 uses `acl_wet`. Small cut edges ⇒ M4 extrapolates `adve` from parallel wet links. Ghost values are needed only for stencils that read solid‑cell `ucx/ucy` (A2). | **Yes — M2/M4 (M4 slice 2); ghost fill slice 2.** |
| Cell‑centre velocity (used by advection, friction `v`, viscosity, output) | Not applicable (u, v are separate points) | Today: ad‑hoc `wcxy`‑normalised weights in cut cells. M3: exact Perot over the wet polygon about the wet centroid, with the segment as a zero‑flux face (§5.3). An optional projection `u_c ← u_c − (u_c·n_b)n_b` is available as a switch (default off). | **Yes — M3 (slice 1).** |
| Tangential condition | Neumann on `u_t` via ghost (Eq. 19–20) | Free slip = no wall stress (current `irov = 0` behaviour for walls). For immersed segments nothing is added to `suu`. | No. |
| Horizontal viscosity | Includes GPs | FM viscosity acts through links; there is no link across the segment ⇒ zero stress = free slip. Smagorinsky and `vicouv` near banks use `ucx/ucy`, so they benefit from M3. | Indirect. |
| Wetting/drying | — | Unchanged (`epshu`, `hu`, `kfs`). A cut cell that dries behaves as an ordinary cell with smaller `ba`. Bank drying on a moving shoreline is out of scope. | No. |
| Boundary conditions | — | Open boundaries must lie on fully fluid links (checked). | Check only. |
| Linear system | Tridiagonal ADI lines; the paper iterates 6–10× | Unchanged global system. The matrix stays symmetric and diagonally dominant because `bbr = bb + a1/Δt`, with `a1 ≥ floor`. | No. |
| Time step | Courant up to ~10 | `setdtorg`: Δt ∝ `vol1/Σq_out`. With floor fraction φ the worst cut‑cell Δt ≈ φ·Δt_full. **Instrument** (§5.5); do not assume stability. | Diagnostic. |

Ghost reflection used in slice 2 (paper Eqs. 19–20), applied to the cell‑centre vector at a ghost
cell:

```
u_GP = −u_IP (nx² − ny²) − 2 v_IP nx ny
v_GP =  v_IP (nx² − ny²) − 2 u_IP nx ny     ⇒ (u_GP+u_IP)·n = 0,  u_t,GP = u_t,IP
```

FM has collocated `ucx`/`ucy` at cell centres, so the paper's u↔v interpolation step (§3.1
step 1) and the GP iteration (6–7 iterations) are **not needed**. One BI/IP per ghost cell is
enough. The only iteration left is when the IP stencil itself contains a ghost cell. That is
resolved by the BI‑constrained system, so no fixed‑point iteration is required.

### 5.3 Momentum treatment on cut cells (M1–M4) and momentum conservation [R]

**Why the change looks smaller than in the paper.** Much of the paper's momentum work comes from
Delft3D 4 specifics that FM does not share [V]:

- separate u‑ and v‑points that need ghost values of both, plus u↔v interpolation;
- ghost values inside the implicit Red‑Black Jacobi solve of the uncoupled ADI stage;
- the wide cyclic finite‑difference advection stencil.

FM has one normal velocity per face and collocated `ucx/ucy`. Its advection and viscosity are
explicit. Its default advection (`advec.f90:192‑203`) is a face‑flux sum, so a non‑existent face
carries no momentum. What **does** carry over is the paper's consistency work: positions,
distances and weights on and around cut cells (§3.2.1, §3.2.2.2, App. A, Figs. 3a, 3c, 3d). In FM
those items are M1–M4.

**Notation.** For a link `L` with neighbour cells `k1`, `k2`:

- `c1`, `c2` are the wet centroids (equal to `xz` for uncut cells);
- `n` = (`csu`, `snu`) and `t` is the tangent;
- `xm` is the midpoint of the wet part of the face;
- `d_n = (c2 − c1)·n` and `d_t = (c2 − c1)·t`.

For a cut cell, `s1` is the volume mean over the wet polygon, so to second order it is ζ at `c`.

**M1 — pressure gradient (dominant error).** For a linear ζ:

```
ζ2 − ζ1 = ∂ζ/∂n · d_n + ∂ζ/∂t · d_t      ⇒      ∂ζ/∂n|face = (ζ2 − ζ1)/d_n − ∂ζ/∂t · d_t/d_n
```

FM today uses `(ζ2 − ζ1)·dxi`, with `dxi = 1/|xz2 − xz1|`. Next to a cut cell the centroid moves
by up to ~dx/2, so the local relative error in `∂ζ/∂n` is O(1) whenever ∇ζ has a component along
the centroid shift. In the §4.1 uniform channel, ∇ζ is parallel to the bank and the shift is
mostly normal to it, so the error is small there. In bends, set‑up or any flow with a gradient
across the channel it is large. This is the paper's "HCG1 → HCG2" gap, and it directly drives
near‑bank velocity through the friction balance.

- **Step 1 (slice 1, implicit, keeps the matrix structure).**
  - In `furu` (`furu.f90:147`), for IBM links use `gdxi = agp/d_n` instead of `agp·dxi(L)`. It
    then enters both `cu` (implicit part, therefore `fu` and the `s1ini` matrix) and the explicit
    `(1−teta)` part consistently.
  - The matrix stays a 2‑point link stencil, symmetric, and diagonally dominant (`d_n > 0` always,
    because `c1` and `c2` lie on opposite sides of the face).
  - Guard: `d_n ≥ d_min = 0.25·dx`. Clipped links are counted and reported.
  - Global `dxi` is untouched. Transport diffusion keeps the uncut distance; this is a documented
    limitation.
- **Step 2 (slice 2, explicit, stability study).**
  - The gradient correction is `−(∂ζ/∂t)·d_t/d_n` on `∂ζ/∂n`. Because momentum carries
    `−g·∂ζ/∂n`, this means adding `+g·(∂ζ/∂t)·d_t/d_n` to `du` in `furu`. `∂ζ/∂t` at the face comes from least‑squares
    gradients of `s0` in `k1`, `k2` (wet neighbours only, Cartesian lattice stencil).
  - `furu` is called once per step attempt, **before** the wet/dry loop
    (`step_reduce_hydro.f90:112‑114`), so the correction is lagged by one time step.
  - Mitigations: limit `|correction| ≤ α·|g·(ζ2−ζ1)/d_n|` (α = 1, calibrated); apply it only on
    links with `edge_frac ≥ f_se`.
  - The paper reports that its explicit equivalent was unstable in the coupled step. If ours is
    unstable too, the fallback is the paper's partially implicit form. That needs matrix couplings
    outside `ccr(Lv2(L))`, i.e. a change to `s1ini` assembly and `pack_matrix`. This is the
    **Strategy 2 → 3 decision point** (Checkpoint E).
- An equivalent alternative is to extrapolate ζ from `c` to `xz`, `ζ* = ζ_c + ∇ζ·(xz − c)`
  (paper App. A). It has the same order but no implicit part. Step 1 is preferred because it
  keeps the dominant normal part implicit.

**M2 — cut‑link geometry.**

- *Control volume and interpolation weights.* `acl_wet = ((xm − c1)·n)/d_n`. It is used through
  an IBM hook in `advec` for `volu = acl_wet·vol1(k1) + (1−acl_wet)·vol1(k2)` and for the
  `acl·qu1 + (1−acl)·qu2` weighting (`advec.f90:411‑425`). Global `acl` is unchanged because the
  Perot weights of uncut neighbours and `walls(10/11)` use it.
- *Bed levels* (paper Fig. 3c), for **`BedlevType = 1` only** (decision D7). Type 1 is the bed
  level type required for morphodynamics, which is where this work is heading.
  - In type 1, `bl(k)` is a cell‑centre (tile) value interpolated at `xz`, and
    `bob(·,L) = max(bl(k1), bl(k2))`. No net‑node `zk` is involved, so the only problem is that
    `xz` of a cut cell can lie **inside the solid** and pick up bank‑top bathymetry.
  - M2 re‑evaluates `bl(k)` of cut cells at the wet centroid `c`. The step runs after the
    `bedlevel` initial field is applied and before `bob` is formed in `setbobs` (A10).
  - POC default: least‑squares linear extrapolation from the `bl` of uncut wet neighbours to `c`.
    It does not depend on the input format and also works for samples, initial fields and
    restart.
  - Option (later): re‑interpolate the `bedlevel` initial field at `c` instead of `xz`, which is
    more faithful for real bathymetry.
  - `bob` then follows from the existing `max(bl)` rule, so cut links need no extra code.
  - Without M2, a bank top inside the solid raises `bl`/`bob` of near‑bank cells and links, and
    biases `hu` and friction.
  - Morphodynamics (future): in type 1 the bed evolves at cell centres, including cut cells,
    through the sediment balance over the wet faces. M2 is applied at initialisation only and must
    not overwrite morphological updates. `setbobs` after `bathyupdate` keeps `bob = max(bl)`.
  - Review (2026-11-22): the M2 bed reconstruction stays enabled by default, without a flag. A
    type-1 bed is piecewise constant within a cell, but a cut cell's value is sampled at `xz`, which
    may lie inside the solid. Its wet part is then not represented, so the bed at the wet centroid is
    the value that should drive `bob`. Disabling M2 brings back the bank-top bias above and makes
    I8 fail. Revisit only if the bed input is sampled at the wet centroid of cut cells.
  - Other `BedlevType` values are rejected when IBM is on.

**M3 — wet‑polygon Perot reconstruction (free slip built in).** For a polygon Ω with wet area
`A_w`, centroid `c`, wet faces `f` (length `l_f`, midpoint `x_f`, outward normal velocity `u_n,f`)
and immersed segment `b`:

```
u_c = (1/A_w) · Σ_{f wet} (x_f − c) · u_n,f · l_f          [segment term (x_b − c)·u_n,b·l_b omitted]
```

For any constant `u`, `Σ_all faces (x_f − c)(u·n_f) l_f = A_w·u` exactly. The midpoint rule is
exact for a linear integrand. So dropping the segment is exact whenever `u·n_b = 0`: uniform
flow along a planar wall is reconstructed exactly, and the omitted term is the physically zero
wall flux.

In FM weight form, for the cut‑cell side of link `L`:

- `wcx1(L) = (x_f − c1)_x · l_f / A_w` and `wcy1(L) = (x_f − c1)_y · l_f / A_w` for `k1`;
- `wcx2/wcy2` use `−(x_f − c2)`, because the outward normal velocity of `k2` is `−u1`.

`A_w` is the **geometric wet area**, not the floored continuity control-volume area `ba_used`. Perot
weights reconstruct the physical cell-centre velocity from the wet-face fluxes; the continuity floor
must not scale that velocity. In a floored cut cell this preserves the uniform-flow reconstruction
`u_c = u`, whereas using `ba_used` gives `u_c = (A_w/ba)·u` and biases velocity low. The user judged
the smooth c05 result to be good and, on 2026-12-16, agreed to restore the geometric denominator and
investigate the c36 bank-side spikes independently rather than retain the velocity bias. The
geometric denominator was associated with large c36 spikes in a prior run (max 9.2 m/s versus
2.09 m/s with `ba_used`); their root cause is not established by that comparison, so the spike
investigation remains open. Test `test_perot_weights_use_geometric_wet_area` covers a sliver whose
continuity area is floored to 10 m² while its geometric wet area is 0.05 m².
The current `wcxy` normalisation (`setlinktocenterweights.f90:141‑168`) is replaced for IBM cut cells.

- `Perot_weight_update == PEROT_UPDATE` recomputes the weights each step
  (`flow_run_single_timestep.f90:98‑101`) and would overwrite this. It is therefore rejected
  together with IBM, or IBM re‑applies its weights after that call — decide in W4.
- The projection safeguard `u_c ← u_c − (u_c·n_b)·n_b` stays as an option (default off), because
  `u_n` at the centroid of a curved wall is not exactly 0. The diagnostic `u_c·n_b` is always
  reported.
- `ucxu/ucyu` (advection) and Coriolis `ucxq/ucyq` inherit the change automatically. W0 verifies
  that `setucxucyucxuucyunew` uses `wcx1…` for all of them.

**M4 — small cut edges** (paper Fig. 3d, slice 2). For IBM links with
`edge_frac < f_se` (default 0.5, as in the paper):

- replace `adve(L)` after `advec` (in `advecdriver`, before `setextforcechkadvec`) by a one‑sided
  linear extrapolation from the two nearest parallel wet links in the same lattice row, away from
  the bank (index arithmetic on the Cartesian lattice);
- fall back to the nearest wet link;
- links with `edge_frac < 1e‑3` are closed (`wu = 0`); the area change is reported.

**Momentum conservation.**

- *Paper:* claims mass conservation only; its advection is the non‑conservative cyclic
  finite‑difference scheme.
- *FM:* `iadvec = 33` accumulates `uqc = Σ qa·ucxu` per cell with telescoping face fluxes (cell
  level), then interpolates to the link equation with `acl`/`volu`. FM is therefore not discretely
  momentum‑conserving on any mesh, with or without IBM.
- *Physics:* with a bank, total momentum changes by the bank's normal pressure force. Free slip
  means only that the bank exerts **no tangential** force.

POC requirements and how each is checked:

| Requirement | How it is met | Check |
|---|---|---|
| No momentum flux through the bank | Structural: the segment has no face, `qa = 0` | U‑tests on `uqc` with a closed segment; budget metric |
| No tangential wall stress (free slip) | Nothing added to `suu` for immersed segments | Code review; budget metric |
| No spurious force from geometry inconsistency | M1, M2, M3 | Wind set‑up basin (I9): zero‑velocity equilibrium; along‑channel momentum budget (I4) |
| Mass conservation | Unchanged continuity (`cutcelwu`) | Water balance (I1–I9) |

### 5.4 Solver call sequence (IBM on) [R]

```
flow_modelinit
  readMDUFile                         → ibm_read_config + config‑level validation (LEVEL_ERROR)
  flow_geominit(...)
    delete_dry_points_and_areas; cutcell_list(6,1)        (existing)
    cosphiunetcheck(1)
    ► ibm_check_cartesian(xk,yk,netcell,…) → reduce over ranks → error if not Cartesian
    getcellsurface …            ► ibm_save_full_area (ba_full)
    wu …                        ► ibm_save_full_width (wu_full)
    acl/dxi …                   ► ibm_save_full_link_metrics (acl_full, dxi_full)
    cutcell_list(4,2); weights; cutcell_list(5,3)          (existing; Baorgfracmin set by IBM)
    walls; setwallorientations; setlinktocenterweights      (existing)
    ► ibm_build_geometry   (final phase only): classes, fractions, segments, normals,
        wet centroids, clink metadata (dxi_wet, acl_wet, d_t), image points
      → ibm_crosscheck_cutcelwu
      → ibm_set_perot_weights (M3: overwrite wcx*/wcy* on cut‑cell sides)
      → ibm_report (dia)
  flow_flowinit
    bedlevel initial field (bl at xz) ► ibm_set_wet_bed (M2: bl of cut cells at wet centroid)
    setbobs (line 934)          (existing; BedlevType 1 ⇒ bob = max(bl), so M2 propagates)
    setucxucyucxuucyunew (line 951) ► ibm_apply_velocity_bc (projection option, ghost fill)
per step:
  flow_run_single_timestep: if Perot_weight_update == PEROT_UPDATE → rejected with IBM (or re‑apply M3)
  flow_initimestep
    setau; setumod
      setucxucyucxuucyunew (setumod.f90:115/126) ► ibm_apply_velocity_bc
    advecdriver
      [itstep==3 branch] setucxucyucxuucyunew (advecdriver.f90:82) ► ibm_apply_velocity_bc
      advec               ► (M2) IBM volu/acl_wet for clink links (advec.f90:411‑425)
                          ► (slice 2) reads ghost‑filled values
      ► (M4, slice 2) ibm_small_edge_advection(adve)  — before setextforcechkadvec
  step_reduce_hydro
    furu (line 112)       ► (M1 step 1) gdxi = agp/d_n on clink links
                          ► (M1 step 2, slice 2) explicit tangential correction in du
    volsur; s1ini; s1nod; solve_matrix …                   (unchanged)
  flow_finalize_single_timestep               ► ibm_update_diagnostics (when map/his output due)
```

`ibm_apply_velocity_bc` does the following:

- optional projection in cut cells (default off; M3 already makes the reconstruction wall
  consistent);
- slice 2: ghost fill;
- it operates on owned cells; `ucx/ucy` are then exchanged with `update_ghosts(ITYPE_SALL)` where
  the existing code already does this. W0 checks where that happens; if it does not, add a single
  exchange after the correction.

Every IBM hook is guarded by `if (ibm%active)` (and, in `furu`/`advec`, by a per‑link flag looked
up through `clink`). So `ImmersedBoundary = 0` executes no extra arithmetic and results stay
bit‑identical. The `furu` and `advec` hooks are inside hot loops: implement them as a
precomputed per‑link override array (`gdxi_ibm(L)`, 0 = not IBM) to avoid branching cost, and
measure the overhead with IBM off (target < 1 %).

Iteration and convergence: no new iterations. The FM nonlinear `s1` loop
(`step_reduce_hydro.f90:200‑322`) is unaffected. IBM changes static geometry (`ba`, `wu`, `bob`,
weights), the coefficient `gdxi` inside `fu` (still a 2‑point link term), and explicit terms.
Only the fallback for M1 step 2 (partially implicit) would change the matrix structure.

### 5.5 Configuration and diagnostics

**MDU keywords [R]** (read next to `Cutcelllist` in `unstruc_model.f90:646` and next to
`Baorgfracmin` at 1119; written next to 2796/3368 only when non‑default or `writeall`, so effective
MDU files of existing models do not change):

| Section | Key | Default | Meaning |
|---|---|---|---|
| `[numerics]` | `ImmersedBoundary` | `0` | 0 off; 1 = POC IBM (Cartesian 2D, free slip). |
| `[numerics]` | `ImmersedBoundaryMinAreaFrac` | `0.1` | Floor on cut‑cell area fraction (sets `Baorgfracmin` if that is 0). |
| `[numerics]` | `ImmersedBoundaryMergeAreaFrac` | `0.01` | Small-cell merging (mechanism (i)), on by default. A cut cell with wet area below this fraction of its full area is merged into the wet neighbour across its narrowest shared wet edge (its links are rewired). Range [0, 1]. Supported with MPI (see §5.6). |
| `[numerics]` | `ImmersedBoundaryCartesianTol` | `1e‑6` | Relative tolerance of the Cartesian check. |
| `[numerics]` | `ImmersedBoundaryTangentialCorrection` | `0` (slice 1) | M1 step 2 on/off. The default becomes 1 only if the stability study passes. |
| `[numerics]` | `ImmersedBoundarySmallEdgeFrac` | `0.5` | M4 threshold `f_se` for small‑edge advection treatment. |
| `[numerics]` | `ImmersedBoundaryProjection` | `0` | Optional free‑slip projection of `u_c` in cut cells (M3 safeguard). |
| `[geometry]` | `Cutcelllist` (existing) | — | Bank polygon(s). Required when `ImmersedBoundary = 1`. |

Reusing `Cutcelllist` avoids a second polygon reader and a second cut‑cell pipeline in the POC.
A dedicated `ImmersedBoundaryFile` can be added later without breaking input. **Decision D1
(before coding)** confirms this choice. Each `.pol` file may hold several `dmiss`‑separated
polygons; the IBM crossing search must close and search each one separately (F13).

**Additional configuration rules (review 2026‑10‑31).**

- `BedlevType = 1` needs `[geometry] Conveyance2D ≤ 0` (FM default is 1, which `flow_geominit`
  rejects for `BedlevType < 3`). With IBM on, check this in `readMDUFile` and stop with
  `ImmersedBoundary=1 requires Conveyance2D = -1 or 0 with BedlevType=1` (F4). The POC cases use
  `Conveyance2D = -1` (R = `hu`), the closest to the analytical Chézy solutions.
- Keywords whose feature is not implemented yet are **rejected**, not silently ignored (F5):
  `ImmersedBoundaryTangentialCorrection = 1` until W7, `ImmersedBoundaryProjection = 1` until
  `ibm_apply_velocity_bc` exists (W4), and any non‑default `ImmersedBoundarySmallEdgeFrac` until
  W8 (or warn that it only flags links).
- `jsferic` is known only after the net file is read. Check `jsferic == 0` in `flow_geominit`
  next to the Cartesian check, not in `readMDUFile` (F6). `readMDUFile` keeps the checks on keys
  it owns (`kmx`, `FlowSolver`, `Nonlin2D`, `AdvecType`, `BedlevType`, `Conveyance2D`,
  `PerotWeightUpdate`, `PerotType`).

**Cartesian criteria [R]** — all must hold (computed on all 2D net cells local to the rank, then
`reduce` so every rank agrees):

1. `jsferic == 0`; no 1D net links (`numl1d == 0`); `kmx == 0`.
2. Every 2D net cell has exactly 4 nodes (no triangles or pentagons ⇒ mixed meshes rejected).
3. Global spacing: `dx` = median |Δx| over x‑aligned links, `dy` likewise (dx ≠ dy allowed).
4. Every 2D net link is axis‑aligned:
   - either `|Δy| ≤ ε·min(dx,dy)` and `| |Δx| − dx | ≤ ε·dx`,
   - or the same with x and y swapped.

   Rotated or skewed grids fail this test and are reported with the measured angle and skew.
5. Every net node lies on the lattice: `|(x−x0)/dx − nint(·)| ≤ ε` (and likewise for y), where
   `x0, y0` = the minimum node coordinates. Non‑uniform spacing fails here.
6. Uniform `dx`, `dy` across ranks (`reduce` min/max).
7. "Nearly Cartesian" = passes with ε (default `1e‑6`, user‑adjustable up to `1e‑3`). Above that:
   rejected. The message reports `max_dev`, the first offending node/link and its coordinates.

Example messages (`mess(LEVEL_ERROR, …)`):

- `ImmersedBoundary=1 requires a Cartesian 2D mesh: net link 1234 at (x,y) deviates 3.2e-3 (tol 1e-6) from axis alignment.`
- `ImmersedBoundary=1 requires Cutcelllist with at least one polygon.`
- `ImmersedBoundary=1 is not supported with kmx>0 / spherical coordinates / FlowSolver=<x> / Nonlin2D>0 / Perot weight update / BedlevType=<x> (only BedlevType=1).`
- `ImmersedBoundary=1: active region of cell <k> is split by the immersed boundary; refine the grid or simplify the polygon.`

Warnings: `irov /= 0` ("applies to mesh walls only; immersed boundary uses free slip");
`ndegenerate > 0`; `nfloored > 0` with `area_deficit`; `nclipped_dn > 0` (M1 links with
`d_n` clipped to `d_min`); `nclosed_small_edges > 0` (M4).

**Diagnostics in the `.dia` file**:

- the Cartesian result (`dx, dy, x0, y0, max_dev`);
- `ncut`, `nghost`, `nfloored`, `min_area_frac`, `area_deficit`, the cross‑check result and a
  timing line;
- number of IBM links, min/max of `d_n/dx` and `acl_wet`, `nclipped_dn`, `nsmall_edges`;
- when M1 step 2 is on: per map interval, max \|correction\| / \|main term\| and the number of
  limited links.

**Map output** (new `[output] Wrimap_immersed_boundary = 0|1`, pattern of
`map_write_settings%s1`, A8):

- `mesh2d_ibm_cell_class` (face, int);
- `mesh2d_ibm_area_fraction` (face);
- `mesh2d_ibm_edge_fraction` (edge);
- `mesh2d_ibm_normal_x/y` (face, fill value for non‑cut cells);
- `mesh2d_ibm_normal_velocity` (face, `u_c·n_b`, time‑dependent);
- `mesh2d_ibm_tangential_velocity` (face, time‑dependent);
- `mesh2d_ibm_wet_centroid_x/y` (face) and `mesh2d_ibm_dn_ratio` (edge, `d_n/dx`) for checking
  M1/M2;
- `mesh2d_ibm_tangential_correction` (edge, time‑dependent, M1 step 2 only).

**Bank lines (implemented):** the solid bank polygons (`ibm_state%bank_polygon`) are written
whenever `ImmersedBoundary = 1`, independent of `Wrimap_immersed_boundary`, every map step. They are
stored without mesh topology (UGRID node coordinates are static and cannot move). Each bank is one
CF cell with time-dependent bounds:

- `ibm_bank_number(time, ibm_bank)` is the data variable, with `coordinates = "ibm_bank_x ibm_bank_y"`;
- `ibm_bank_x/y(time, ibm_bank)` hold the mean vertex position, with `bounds = "ibm_bank_x_bnd"` and
  `"ibm_bank_y_bnd"`;
- `ibm_bank_x_bnd/y_bnd(time, ibm_bank, ibm_bank_max_vertex)` hold the polygon vertices, padded with
  `_FillValue`.

QUICKPLOT plots `ibm_bank_number` as polygons in an X-Y view and steps through time, because it reads
coordinate bounds at the selected time (`netcdffil.m`, `Geom = 'POLYG'`). By default **Fill Polygons**
is unticked, so the banks are drawn as outlines (lines). CF simple geometries
(`geometry_type`, `node_count`) are not used, because QUICKPLOT reads their nodes as static. The bank
count and the maximum vertex count are fixed when the map file is created. This is after
`ibm_initialize_bank_retreat` (called from `flow_modelinit` via `flow_sedmorinit`), which inserts the
movable midpoint (4 → 5 vertices). Retreat only moves that midpoint, so the banks are written at every
map time (checked on c35 with `ImmersedBoundaryBankRetreatRate = 0.001`, 2 h, 5 map times, midpoint
y 867.25 → 859.14). If future bank dynamics add banks or vertices, that map step is skipped with a
warning, so the capacity must then be reserved at creation. The data is written by `unc_write_map_filepointer_ugrid`
(`unstruc_netcdf.f90`) through `ibm_bank_count`, `ibm_bank_max_vertex_count` and
`ibm_pack_bank_polygons` (`m_immersed_boundary.f90`).

These are the near‑bank quantities a future erosion model will consume.

**Performance instrumentation**: add `timstrt/timstop('IBM velocity BC', handle)`. Use the
existing `map_write_settings%dtcell` / `flowCourantNumber` (`setdtorg.f90:129‑135`) output to show
which cells limit Δt. Report the fraction of steps limited by cut cells in `ibm_report`.

### 5.6 Serial / MPI behaviour

- Geometry is built per rank on the local net (owned and ghost cells). It is deterministic, so
  owned and ghost copies agree (A3; verified by a test that compares `ba`/`edge_frac` after
  `update_ghosts`).
- The Cartesian check and diagnostics are reduced with the existing `reduce_*` helpers in
  `partition.F90`. Reduce the verdict **and** `dx`, `dy` (min/max) and `x0`, `y0` (min), so all
  ranks use the same lattice (F10; today only the verdict is reduced).
- The velocity BC is computed on owned cells. Ghost‑cell values come from the existing
  `ITYPE_SALL` exchange of `ucx/ucy`.
- Stencil radius: ≤ 2 cells; 4 cell‑based ghost layers (`partition.F90:447`) are sufficient.
- Partitioning (METIS or polygon) needs no change. A cut cell on a partition edge is valid.
- Memory: O(N_cut·~25 doubles + N_ghost·~20 doubles + 2·(ndx+lnx)) — negligible.
- CPU: geometry O(N_cut·N_polyseg_local) once, using the existing k‑d tree; per step O(N_cut).

---

### 5.7 Option interactions and compatibility (matrix)

Each row names how IBM treats an existing feature: **Supported** (works with IBM on), **Rejected**
(fatal error at input time), **Ignored** (no effect, must be documented), or **Planned** (target
behaviour, not yet implemented). The test column names the proving test (§7). "Target" means the
status must be re-checked before the work package is closed.

| Feature | IBM treatment | Status | Proving test / evidence |
|---|---|---|---|
| `BedlevType` | Only `1` accepted; other values rejected (§5.5) | Implemented (W1, F4) | Config-error test in §7.1 (target) |
| `Conveyance2D` | Must be ≤ 0 with `BedlevType = 1`; POC uses `-1` | Implemented (W1, F4) | Config-error test (target) |
| `jsferic` | Must be 0; checked in `flow_geominit` with the Cartesian check | Implemented (W2, F6) | U1–U8 (`test_ibm_cartesian`) |
| `kmx > 0` | Rejected (3D not in scope) | Implemented (W1) | Config-error test (target) |
| `FlowSolver` | Only the supported solver; others rejected (§5.5) | Implemented (W1) | Config-error test (target) |
| `Nonlin2D > 0` | Rejected | Implemented (W1) | Config-error test (target) |
| Spherical coordinates / 1D or 1D2D links (`numl1d > 0`) | Rejected by Cartesian criteria 1 (§5.5) | Implemented (W2) | U1–U8 |
| Mixed or non-quad cells (triangles, pentagons) | Rejected by Cartesian criterion 2 | Implemented (W2) | U1–U8 |
| Rotated or non-uniform grid | Rejected by Cartesian criteria 4–5 | Implemented (W2) | U1–U8; U3/U4 rejection messages |
| Multiple polygons in `Cutcelllist` | Required: each polygon is closed and searched separately (F13) | Required (F13); check in U9–U16 | U9–U16 (`test_ibm_geometry`); multi-polygon test (target) |
| Small-cell merge (`ImmersedBoundaryMergeAreaFrac > 0`) | Supported with IBM on, serial and MPI; default 0.01; not re-applied on map restart | Implemented (on by default) | `test_ibm_geometry` merge tests (3); `test_mdu_file_read_write` round trip; c05 1 h and 8 h runs; c06 serial and 2-rank runs complete without error |
| `ImmersedBoundaryTangentialCorrection = 1` | Rejected until W7 (F5) | Planned (rejection implemented as in §5.5) | Rejection message test (target) |
| `ImmersedBoundaryProjection = 1` | Rejected until `ibm_apply_velocity_bc` exists (W4) | Planned | Rejection message test (target) |
| `ImmersedBoundarySmallEdgeFrac ≠ default` | Rejected or warned until W8 | Planned | Rejection/warning test (target) |
| Open boundaries | Target: cut boundary links allowed (§5.1, §5.2). Current: F2 rejects them | Planned (blocked by F2) | No end-to-end test yet; U32 uses a synthetic virtual boundary |
| Wetting and drying | Unchanged `kfs`/`hu` logic; a dried cut cell acts as an ordinary cell with smaller `ba`. Moving bank shorelines are out of scope (§5.2) | Planned (see §9.1) | Target test in §7.2 |
| Map restart | Restart holds state only (§2.2). Wet-bed fit must not overwrite evolved `bl` after restart (F9) | Planned (F9 open) | Target restart test (§7.2) |
| Morphology (bed update) | Out of scope for this phase; banks static (superseded: bank retreat is in §9.3, merging under motion in §9.3.1) | Out of scope | §9.1 |
| IBM off | Bit-identical to the pre-IBM code (§5.5) | Verified: 33/33 f600 cases bit-identical to `8079e737ae` (§0). MPI IBM-off not covered | Done; MPI IBM-off run open |
| Hot-loop overhead, IBM off | `furu`/`advec` hooks must cost < 1 % (F11) | Not measured | Timing run (target, §8) |
| MPI (`jampi > 0`) | Owner-only fitting and reductions (§5.6); owner-decided merge shared with ghosts | Partly implemented (W2, F10); c06 2-rank smoke and merge runs pass. Serial vs 2-rank c06 differs by 1.6e-2 m/s with merge off too (cause not identified) | I5 serial/MPI equivalence (§7.2), not yet met |

## 6. File‑ and symbol‑level implementation work plan

**W0 — Spike (no merge)**

- Objective: close assumptions A1–A11.
- Files: read only, plus a scratch model built from `e02_dflowfm/f004_bottomfriction/c080_chezy_uniform`.
- Method:
  - run the oblique channel with `Cutcelllist` only;
  - dump `ndx`, `ba`, `wu`, `kfs` and stencil arrays;
  - instrument `sethigherorderadvectionvelocities`;
  - check `flow_geominit` phases;
  - test TestBench expected‑failure support;
  - search for a periodic boundary facility;
  - trace the uses of the `wcx1…` weights, `setbobs` call sites and `dxi` in the momentum path
    (A9–A11);
  - measure, on the I3 set‑up, the size of the M1 error: compare `(ζ2−ζ1)·dxi` with the analytic
    `∂ζ/∂n` on links next to cut cells, for the oblique channel and the wind set‑up basin.
    This quantifies the problem before any fix;
  - reproduce the existing `Cutcelllist` SIGSEGV for polygons with > 100 vertices
    (`cutcelwu.f90:98‑100`, `split_pol`) in a Debug build. Decide between fixing it (separate PR)
    and limiting polygon size (§7.2 "Test‑case creation", item 6).
- Completion: a short note answering A1–A11, with the M1 error measurement, attached to the PR.

**W1 — Configuration**

- Objective: opt‑in keywords and config‑level validation.
- Files/symbols: new module variables in `m_immersed_boundary` (or `K/dflowfm_data/m_flowparameters.f90`
  for the integer flag next to `irov`, line 220). `readMDUFile` (`K/dflowfm_data/unstruc_model.f90`
  near 646 and 1119), `writeMDUFilepointer` (near 2796, 3368), defaults in the same reset routine as
  `irov` (`m_flowparameters.f90:825`).
- Depends on: none.
- Algorithm: `prop_get` plus checks against `kmx`, `flow_solver`, `nonlin2D`, `md_cutcelllist`.
- Compatibility: keywords written only when non‑default.
- Done when: the MDU round‑trip unit test passes and the error tests pass.
- Status (2026‑10‑31): implemented, U23 passes. Still to do: `Conveyance2D` check (F4), reject
  unimplemented keywords (F5), move the `jsferic` check to W2 (F6), U24.

**W2 — Cartesian detection**

- Objective: `ibm_check_cartesian` (pure on arrays) and its wrapper using `network_data`.
- Files: `K/dflowfm_kernel/prepost/m_immersed_boundary.f90` (new). Call site:
  `K/dflowfm_kernel/prepost/flow_geominit.f90` after line 297.
- Depends on: W1.
- Algorithm: §5.5 criteria; MPI reduction via `partition.F90` helpers.
- Done when: unit tests U1–U8 pass, and an existing non‑IBM model shows unchanged results.
- Status (2026‑10‑31): implemented, U1–U8 pass. Still to do: `jsferic == 0` check here (F6);
  reduce `dx`, `dy`, `x0`, `y0` across ranks (F10).

**W3 — IBM geometry build**

- Objective: classification, fractions, segments, normals, saved full metrics, cross‑check.
- Files: `m_immersed_boundary.f90`. Call sites in `flow_geominit.f90`:
  - save `ba_full` after line 403;
  - save `wu_full` after the `wu` block (975‑995);
  - set `Baorgfracmin` before line 1165;
  - build after line 1314.
- Depends on: W2.
- Algorithm: §5.1, reusing `dbpinpol`, `crosspoly`/`crosslinkpoly`, `dbdistance`, `normalin` and
  `dAREAN` (`cutcelwu.f90:383`).
- Compatibility: none when off.
- Done when: U9–U16 pass, and the cross‑check matches `cutcelwu` on the oblique‑channel mesh.
- Status (2026‑10‑31): implemented with a design deviation — the geometry is measured from the
  `cutcelwu` polygons `nd(n)%x/y` instead of an independent recomputation, so the cross‑check
  cannot detect wrong cut polygons. The oblique‑channel cross‑check fails (F1). Completion moves
  to W3b.

**W4 — Wet‑polygon Perot reconstruction, M3 (slice 1)**

- Objective: exact Perot weights over the wet polygon for cut cells; optional projection
  safeguard.
- Files: `m_immersed_boundary.f90` (`ibm_set_perot_weights`, `ibm_apply_velocity_bc`). Call
  sites:
  - `K/dflowfm_kernel/prepost/flow_geominit.f90` after line 1314 (weights);
  - `K/dflowfm_kernel/compute/setumod.f90` after lines 115 and 126,
    `K/dflowfm_kernel/compute/advecdriver.f90` after 82, and
    `K/dflowfm_kernel/prepost/flow_flowinit.f90` after 951 (optional projection, ghost fill later).
- Config validation: reject `Perot_weight_update == PEROT_UPDATE`, or re‑apply the weights after
  `flow_run_single_timestep.f90:98‑101`.
- Depends on: W3.
- Algorithm: §5.3 M3. Weights `±(x_f − c)·l_f/A_w` on the cut‑cell side of each link; `A_w`
  geometric.
- Compatibility: only weights of IBM cut cells change; the guard keeps the default path
  bit‑identical.
- Done when: U17 and U27 pass, and the oblique IBM case reconstructs uniform flow in cut cells to
  ≤ 1e‑10 relative in a frozen‑velocity test (U27 at model level).
- Status (2026‑10‑31): weights implemented, U27 passes, `PerotWeightUpdate` rejected.
  `ibm_apply_velocity_bc` (projection) and U17 not implemented; the keyword must be rejected
  meanwhile (F5). Model‑level U27 blocked by W3b. Cells flagged cut by `cutcelwu` but classed
  fluid keep legacy weights (F8, fixed in W3b).

**W4b — Consistent pressure gradient and cut‑link geometry, M1 step 1 + M2 (slice 1)**

- Objective: `gdxi = agp/d_n` on IBM links; `acl_wet` in the `advec` control volume; wet bed
  levels.
- Files/symbols:
  - `K/dflowfm_kernel/compute/furu.f90:147` (`gdxi`), using a precomputed override array;
  - `K/dflowfm_kernel/compute/advec.f90:411‑425` (`volu`, `acl` weighting, `iadvL == 33` branch;
    other `iadvec` values are rejected with IBM in the POC);
  - `bl` of cut cells at the wet centroid (`BedlevType = 1`), hook between the `bedlevel`
    initial‑field interpolation and `setbobs` (`flow_flowinit.f90:934`); exact location from W0
    (A10).
- Depends on: W3.
- Algorithm: §5.3 M1 step 1 and M2. Clip `d_n ≥ 0.25·dx` (counted).
- Compatibility: matrix structure unchanged (2‑point, symmetric); IBM off ⇒ override array
  unused.
- Done when: U25, U26, U28 and U29 pass, and I9 (wind set‑up) meets its stage‑1 criterion.
- Status (2026‑10‑31): implemented; U25, U28 and U29 pass, U26 belongs to W7. The wet bed is
  applied in `flow_geominit` just before `setbobs` (after `setbedlevelfromextfile`), and again
  after a restart (F9: skip it when `bl` comes from a map/rst file, or apply only to cells whose
  `bl` was never fitted). The hooks use per‑link `allocated`/`size` checks inside the OpenMP loops
  instead of the planned precomputed override arrays (`gdxi_ibm(L)`, `acl_ibm(L)`); replace them
  and measure the IBM‑off overhead (F11). Open‑boundary links are blocked by F2.

**W3b — Geometry robustness of the integrated cut‑cell path (slice 1, added after review)**

- Objective: make `cutcelwu` + `ibm_build_geometry` correct for the geometries of §7.2, and test
  the integrated path, not only the pure routines.
- Files: `K/dflowfm_kernel/prepost/cutcelwu.f90`, `cutcell_list.f90`, `m_immersed_boundary.f90`,
  `flow_geominit.f90`; new integrated unit tests in `test/src/test_ibm_geometry.f90` (or a new
  `test_ibm_cutcell.f90`, added to `F90FILES` and `F2HFILES`).
- Depends on: W3, W4, W4b. Blocks W5 and W6.
- Tasks:
  1. **Node snapping in `cutcelwu` (F1, F8).** Before building cut polygons, set `kc = 1`
     (solid) for every node within `tol_snap = 1e‑8·dx` of the polygon. Count a link as crossed
     only if its two nodes have different `kc`; ignore crossings at a link end point. A cell
     without a crossed link and without a polygon vertex strictly inside is not cut (`kfs`
     unchanged). Fix the misleading "no active grid node" message and the unreachable `cycle`
     (F12).
  2. **Open‑boundary links (F2).** Treat virtual boundary nodes as the mirror of their interior
     cell (class and wet centroid reflected across the boundary face), or exclude boundary links
     from the M1/M2 overrides and keep `dxi`/`acl`. Choose the option that keeps the open
     boundary flux consistent; document it in §5.1.
  3. **Multiple polygons (F3, F13).** Preferred: clip against all polygons of the
     `Cutcelllist` together (`kc = 1` if inside any polygon; one cut polygon per cell from the
     union, e.g. using the existing `jaalltogether`/`jamasks` storage of intersections in
     `cutcell_list`). Minimum: detect a cell cut by more than one polygon, or an active cell whose
     wet polygon lies inside another polygon, and stop with an error naming the cell. Close and
     search each `dmiss`‑separated polygon separately.
  4. **Classification tolerance (F7).** Use a geometric tolerance (`1e‑12` relative) for
     class 0/1/2; every active cell with `0 < area_frac < 1` is class 1.
  5. **MPI (F10).** Fit the wet bed on owned cells only; take ghost `bl` from `update_geom(2)`;
     do not raise an error for a ghost cell with too few neighbours.
  6. **Independent cross‑check (W3 intent).** At least for the cut cells, recompute the wet area
     from the polygon (half‑plane clipping of the square) and compare it with `ba` before the
     floor. This would have caught F1 and F3.
  7. **`>100` vertex limit.** Fix the `split_pol` path of `cutcelwu` (§7.2 item 6), so that a
     curved bank can be one polygon. This removes the need for sector polygons (F3).
- Done when: U31–U36 pass; c05, c09, c14 and the c06 partitioned run initialise without IBM
  errors; for c05, c09 and c14 no active cell lies entirely inside the solid and every cut cell's
  area fraction matches the analytic wet fraction to ≤ 1e‑10 (checked by
  `verify_metrics.py --geometry`).

**W5 — Diagnostics and output**

- Objective: `.dia` report, map variables, timer.
- Files: `m_immersed_boundary.f90` (`ibm_report`); map definitions/writes in
  `K/dflowfm_io/unstruc_netcdf.f90` (pattern near 3993‑4140, `t_unc_mapids` in
  `unstruc_netcdf_data.f90`); `[output] Wrimap_immersed_boundary` in `unstruc_model.f90` near 2130.
- Depends on: W3, W3b, W4, W4b.
- Done when: the variables appear in the map with UGRID attributes, and the TestBench comparer
  reads them.
- Status (2026‑10‑31): not started for the diagnostics below. Bank lines are already written to the
  map (see **Bank lines** under **Map output**, `ibm_bank_number` with `ibm_bank_x/y_bnd`).
  `ncut`, `nfloored`, `min_area_frac`, `area_deficit` and
  `ndegenerate` are computed in `ibm_build_geometry` but not reported; only `nclipped_dn` is
  warned. Also add the `irov /= 0` warning of §5.5.

**W6 — Verification cases (slice 1)**

- Objective: §7 cases I1–I5, I7 (annular), I8 (lake at rest) and I9 (wind set‑up), plus the
  analytical and momentum‑budget script.
- Files:
  - cases under `test/deltares_testbench/data/cases/e02_dflowfm/f600_ibm/…` (D5), created as
    specified in §7.2 "Test‑case creation" (generator, inputs, docs, DVC);
    tracked with DVC (`HOW_TO_DVC.md`);
  - `<testCase>` entries in a new include or in `configs/include/dimr_dflowfm_*.xml`, wired into
    `configs/dimr/dimr_dflowfm_lnx64.xml` and the win64 counterpart.
- Depends on: W4, W4b, W3b, W5.
- Done when: the acceptance criteria in §8, stage 1, are met.
- Status (2026‑10‑31): generator and inputs for c01–c33 exist (§7.2 item 10); DVC pointers are
  staged locally, not pushed or committed. The generator must be updated (§7.2 items 4–5:
  `Conveyance2D = -1`, no bank through net nodes, single or overlapping polygons) and the cases
  regenerated before `dvc push`. No case has run to completion with IBM on.

**W7 — Tangential pressure correction, M1 step 2: stability study (slice 2)**

- Objective: explicit `+g·(∂ζ/∂t)·d_t/d_n` term in `du` (§5.3) with a limiter; decide whether it is stable.
- Files: `K/dflowfm_kernel/compute/furu.f90` (`du`, same override mechanism); LSQ gradient of `s0`
  in `m_immersed_boundary.f90`.
- Depends on: W4b, W6.
- Study:
  - Δt sweep up to the CFL limit; φ ∈ {0.05, 0.1, 0.25}; `teta0` ∈ {0.55, 1.0};
  - cases I4, I7, I9;
  - record growth of `max|u|` in I9 and the steps to steady state.
- Done when: either (a) stable for all sweep points and I7/I9 errors improve per §8 stage 2, so
  the default becomes 1; or (b) unstable, documented, and the decision at Checkpoint E is made
  (partially implicit matrix extension vs Strategy 3).

**W8 — Small cut edges M4 and ghost fill (slice 2)**

- Objective:
  - M4 `adve` extrapolation on links with `edge_frac < f_se`; closing links with
    `edge_frac < 1e‑3`;
  - ghost list, IP stencils, BI‑constrained interpolation, reflection (Eqs. 19–20), storage per
    A1/A2.
- Files: `m_immersed_boundary.f90`; hook in `K/dflowfm_kernel/compute/advecdriver.f90` before
  `setextforcechkadvec`; ghost hook inside or after `sethigherorderadvectionvelocities` only if A2
  shows reads from solid cells.
- Depends on: W4, W0.
- Done when: U18–U22 and U30 pass, and the near‑bank error does not get worse than slice 1 (it
  should improve).

**W8b — Refinement study**

- Objective: §7 case I6 (all of I2/I3/I4/I7 at three resolutions).
- Depends on: W7, W8.

**W9 — Documentation**

- Objective: MDU keyword descriptions (`prop_set` strings), a user‑facing note on restrictions, and
  a test‑case `doc` folder (DVC).
- Depends on: W1–W6.
- Note: the external User Manual is not in this repository; raise a docs ticket.

**Later (not POC)**:

- W10: partially implicit pressure correction (only if W7 outcome (b) and Strategy 2 is
  retained);
- W11: immersed walls as pseudo‑`walls` for `irov = 1|2`;
- W12: 3D (`kmx > 0`);
- W13: moving bank (§9);
- W14: wet‑geometry `dxi` for transport diffusion (consistency with M1).

No CMake changes are required for kernel sources. Test sources must be added to
`src/engines_gpl/dflowfm/packages/dflowfm_kernel/test/CMakeLists.txt` in both `F90FILES` and
`F2HFILES`.

---

## 7. Testing and verification matrix

### 7.1 Unit tests (f90tw/GoogleTest, target `test_dflowfm_kernel_gtest`)

New files `test/src/test_ibm_cartesian.f90` and `test/src/test_ibm_geometry.f90` (suite names
`test_ibm_cartesian` and `test_ibm_geometry`), patterned after `test_pol_to_cellmask.f90`. Each
test builds a small in‑memory lattice (e.g. 6×6, dx = 10 m), so no files are needed.

| ID | Test | Expected |
|---|---|---|
| U1 | Uniform square lattice | accepted; dx, dy, x0, y0 exact |
| U2 | dx ≠ dy rectilinear‑uniform | accepted |
| U3 | Whole grid rotated 10° | rejected, reason "axis alignment" |
| U4 | One node perturbed by 1e‑3·dx | rejected; reports node id |
| U5 | One node perturbed by 1e‑9·dx | accepted |
| U6 | One triangle cell | rejected "4 nodes" |
| U7 | Non‑uniform spacing in x | rejected "lattice" |
| U8 | Lattice with deleted (dry) cells | accepted |
| U9 | Half‑plane cut at 45° through cell centre | area_frac = 0.5, normal = (√½, √½) ± 1e‑14 |
| U10 | Half‑plane at angle atan(43/80), triangle and trapezoid cuts | analytic area and edge fractions ± 1e‑12 |
| U11 | Line through a net node (within snap tol) | node solid, edge fractions ∈ {0, 1}, no zero‑length segment |
| U12 | Line collinear with a face | no cut cells on that face; adjacent cells fluid/solid only |
| U13 | Polygon vertex (90° corner) inside a cell | nseg = 2, area exact, normal = normalised mean |
| U14 | One‑cell‑wide solid spit splitting a cell | error flagged |
| U15 | Conservation bookkeeping: Σ area_frac·ba_full vs analytic fluid area of a closed polygon | relative error ≤ 1e‑12 (no floor) |
| U16 | Floor accounting: `ba_used = max(frac, φ)·ba_full`; `area_deficit` | exact |
| U17 | Projection: random (u, v), any n | `u'·n = 0` ± 1e‑15; tangential unchanged |
| U18 | Image point: \|GP−BI\| = \|IP−BI\|; IP on the fluid side | ± 1e‑12 |
| U19 | Bilinear weights reproduce a linear field exactly | ± 1e‑13 |
| U20 | BI‑constrained system (one or two ghost points) reproduces a free‑slip‑consistent linear field | ± 1e‑10; condition number reported |
| U21 | Reflection Eqs. 19–20 | `(u_GP + u_IP)·n = 0`, `u_t` equal |
| U22 | Narrow channel fallback | flagged as degenerate, finite value |
| U23 | MDU round trip (extend `test_mdu_file_read_write.f90`) | new keys read/written; absent keys ⇒ defaults; effective MDU unchanged when IBM is off |
| U24 | Config validation (`kmx = 1`, `jsferic = 1`, empty `Cutcelllist`, SRE) | `LEVEL_ERROR` path taken (pattern of `test_unstruc_model.f90`) |

Unit tests for the momentum operators (§5.3) live in a new file `test/src/test_ibm_momentum.f90`
(suite `test_ibm_momentum`):

| ID | Test | Expected |
|---|---|---|
| U25 | M1 step 1: linear ζ sampled at wet centroids of cut pairs (all cut types from U9–U13). `(ζ2−ζ1)/d_n` vs analytic `∂ζ/∂n` | Exact (± 1e‑12) when ∇ζ ⟂ `t`; otherwise the error equals `∂ζ/∂t·d_t/d_n` (verifies the decomposition). For comparison, the uncut `dxi` error is reported (should be O(1) for some pairs). |
| U26 | M1 step 2: LSQ gradient on cut stencils exact for linear ζ; corrected `∂ζ/∂n` exact for any linear ζ | ± 1e‑12 |
| U27 | M3: wet‑polygon Perot with constant `u` tangential to the segment, for triangle, trapezoid and pentagon cuts and the 90° corner of U13 (two segments) | `u_c = u` ± 1e‑13. For `u` with a normal component, the result equals the analytic formula (documented). |
| U28 | `acl_wet ∈ (0,1)`; equals `acl` for links not adjacent to cut cells; `d_n > 0`; clipping counted | exact |
| U29 | Wet bed (M2, `BedlevType = 1`): with `bl` = +10 m (bank top) sampled at uncut centres `xz` inside the solid, `bl` of cut cells is re‑evaluated at the wet centroid from wet neighbours, and `bob = max(bl)` of cut links follows | exact for a planar wet bed (± 1e‑12) |
| U30 | M4 extrapolation along a lattice row reproduces a linear `adve` field | ± 1e‑13 |

These run in CI with the existing kernel gtest target, in well under 1 s total.

**Integrated cut‑cell tests (W3b, added after review).** U1–U30 call the pure routines of
`m_immersed_boundary` on hand‑made polygons. U31 covers `cutcelwu(4)` plus IBM union clipping;
U33 covers IBM union clipping directly. The complete `cutcell_list` → `cutcelwu(4/5)` →
`ibm_build_geometry` chain remains untested. Remaining tests should use a small in‑memory net
(`network_data`) and polygon(s), then compare `ba`, `wu`, `nd` and the IBM state with analytic values:

| ID | Test | Expected |
|---|---|---|
| U31 | Oblique bank passing exactly through a net node (slope 43/80 through a lattice node, as in c05) | All mapped internal-face apertures match analytic wet widths and stay within [0, full width]; touched‑only cells not flagged cut (F1, F8) |
| U32 | Bank crossing a virtual boundary (cut cell next to a synthetic boundary link; the fixture has no configured open boundary) | IBM geometry build succeeds; the boundary link has the expected partial wet fraction and preserves its legacy `dxi`/`acl` (F2) |
| U33 | Two polygons sharing an edge across the fluid region, and two half‑planes meeting at a corner inside a cell | Union clipping: exact wet area, no active cell inside the solid; or, minimum fix, an error naming the cell (F3) |
| U34 | Sliver cut with `area_frac` < `ImmersedBoundaryCartesianTol` and a near‑full cut with `area_frac` > 1 − tol | Both class 1, IBM weights applied (F7) |
| U35 | `.pol` file with two `dmiss`‑separated polygons | Both polygons cut; crossings counted per polygon (F13) |
| U36 | Partitioned run (2 ranks) of a small oblique case: `ba`, `wu`, `edge_frac`, `bl` on ghost cells after `update_ghosts` | Identical to owner values; no wet‑bed error on outer ghost cells (F10) |

U36 is an MPI test and may live in TestBench (I5) instead of gtest. Configuration error tests
(U24) are extended with `Conveyance2D = 1`, `ImmersedBoundaryTangentialCorrection = 1`,
`ImmersedBoundaryProjection = 1` (F4, F5) and a spherical net in `flow_geominit` (F6).

### 7.2 End‑to‑end cases (TestBench, `ref="dimr"`, DVC data)

Paper §4.1 inputs [P]:

- tan β = 43/80, so β ≈ 28.26°. The paper text writes "β = tan(43/80)"; this plan reads it as an
  angle with tangent 43/80, consistent with its use as a grid‑slope ratio. Confirm as decision D2.
- Downstream depth h = 4 m; Chézy C = 65 m^½/s; q_s = 5 m²/s; u_s = 1.25 m/s.
- Width W = 500·cos β ≈ 440.4 m. The channel is therefore exactly 500 m wide measured along y,
  which suits boundaries on grid lines.
- S = (q_s / (C·h^{3/2}))² = (5/520)² ≈ 9.246·10⁻⁵.
- Free slip at the banks. The analytical solution is uniform: h = 4 m, |u| = 1.25 m/s, direction β.

The grid resolution of §4.1 is not stated in `Canestrelli16.md`.

Common set‑up [R]:

| Item | Value |
|---|---|
| Mesh | Cartesian, dx = dy = 25 m (≈ 17.6 cells across W). Refinement set: 50 / 25 / 12.5 m. |
| Domain | x ∈ [0, 3000] m. Channel centreline y = y₀ + x·tan β; banks at ±W/(2 cos β) = ±250 m in y. Bounding box ≈ 3000 × 2120 m. The solid region is removed by `Cutcelllist` mode 6. Active cells ≈ 2.4k at 25 m. |
| Bed | `BedlevType = 1`. z_b(x, y) = z_ref − S·s, with s = x cos β + y sin β, given as samples at all cell centres of the box via an `[Initial] quantity = bedlevel` block in `ExtForceFileNew` (triangulation, which is exact at coincident points; `IniFieldFile` is deprecated). The bed is smooth through the solid in I1–I6, so M2 is not exercised there. |
| Inflow | Discharge boundary on the x = 0 grid line between the banks (500 m), Q = q_s·W ≈ 2202 m³/s. |
| Outflow | Water‑level boundary on x = 3000. `.pli` with 2 points at the bank intersections, values ζ = z_b + 4 there. Linear along the line (exact for uniform flow). |
| Friction | `UnifFrictType = 0`, `UnifFrictCoef = 65`. |
| Viscosity | `Vicouv = 0`, Smagorinsky off (to match the inviscid analytical solution). |
| Other | `irov = 0`; `kmx = 0`; `teta0` default; `iadvec` default 33. |
| Initial | ζ = z_b + 4, u = 0. |
| Time | Automatic Δt (`CFLMax = 0.7`); duration 8 h. The friction timescale C²h/(g·u) ≈ 23 min and gravity‑wave transit ≈ 10 min, so 8 h is ample. Map output hourly, his every 10 min. |
| Observations | Centreline points every 250 m; cross‑section at mid‑channel; observation points in the first cut‑cell row on both banks. |
| Expected runtime | ≲ 1–2 min serial Release at 25 m (≈ 2.4k cells). 12.5 m (≈ 10k cells, ~4× more steps) ≲ 15 min ⇒ nightly only. |

| ID | Case | Purpose | Harness / CI |
|---|---|---|---|
| I1 | **Aligned control**: same physics, β = 0, banks on grid lines (W = 450 m = 18·dx), IBM **off** | FM's own accuracy floor for the metrics | TestBench, CI |
| I1b | Same as I1 with IBM **on** (polygon on grid lines) | Degenerate‑geometry path; must equal I1 within 1e‑10 (no cut cells) | TestBench, CI |
| I2 | **Oblique staircase**: β ≈ 28.26°, IBM off, banks as removed cells (`DryPointsFile` polygon, cell‑centre test) | Paper's "Cartesian solution" baseline | TestBench, CI |
| I3 | **Oblique FM cut cells**: `Cutcelllist` only, IBM off | Isolates what FM already gives (continuity cut cell only, paper Fig. 13 "cut‑cell") | TestBench, CI |
| I4 | **Oblique IBM**: `Cutcelllist` + `ImmersedBoundary = 1` | Target | TestBench, CI |
| I5 | I4 on 2 MPI partitions (`dimr_dflowfm_lnx64_parallel.xml` pattern, `-c 2`) | MPI consistency vs I4 | TestBench parallel config, CI |
| I6 | I4, I7 and I9 at three resolutions (50 / 25 / 12.5 m; annulus 4 / 2 / 1 m), with their staircase and cut‑cell‑only variants | Resolution sensitivity / observed order | TestBench, **nightly** |
| I7 | **Annular channel** (§4.2), staircase / cut‑cell‑only / IBM variants [**slice 1**] | Curved banks, superelevation (gradient across the channel) ⇒ sensitive to M1/M3. Near‑bank velocity. | TestBench, CI (≈ 2–5k cells) |
| I8 | **Lake at rest**: oblique closed basin, bed sloping in x and y, bed samples = +10 m (bank top) at cell centres inside the solid, flat ζ, no forcing, IBM on | Well‑balancedness; M2 bed handling; reconstruction noise | TestBench, CI (< 30 s) |
| I9 | **Wind set‑up in a closed oblique basin**: basin rotated by β, flat bed, uniform wind along +x (oblique to every bank). Variants: staircase, cut‑cell only, IBM step 1, IBM step 1+2. | Exact equilibrium has **u = 0** with a planar ζ oblique to the banks, so any velocity is a spurious force from the pressure gradient (M1). | TestBench, CI (< 1 min) |
| N1 | **Non‑Cartesian rejection**: triangular mesh (or perturbed curvilinear) with IBM on | Must stop with the Cartesian error | gtest U3/U4/U6 (CI). TestBench expected‑failure only if A5 confirms support. |
| N2 | Non‑Cartesian mesh with IBM **off** and `Cutcelllist` | Existing behaviour unchanged (no new error) | Covered by the existing regression suite. Add a case if none exists. |

I7 parameters [P]:

- Width 20 m, inner radius 50 m; grid 2 m.
- Centreline slope −0.001, i.e. dz/dθ = −0.06 m/rad.
- C = 40, Q = 40 m³/s.
- Initial water level 1 m.
- Analytical solution: Eqs. 23–24, with D found from Q = ∫ v_θ h dr.

The paper uses periodic BCs. FM support for these is unverified (A6). Without them, use a 270°
open sector with Q inflow and the analytical ζ(r) imposed at the outflow (multi‑point `.pli`), and
evaluate only the middle 90°.

I9 parameters [R]:

- Basin 2000 × 1000 m rotated by β ≈ 28.26° (all four sides closed and oblique to the grid);
  dx = 25 m.
- Depth h = 2 m (flat bed); Chézy C = 65 (for damping only).
- Wind U10 = 10 m/s along +x, constant `Cdbreakpoints` 0.0012; `rhomean`, `rhoair` set
  explicitly.
- Expected slope `dζ/dx = ρ_a·C_d·U²/(ρ·g·h)` ≈ 7.3e‑6, i.e. ≈ 1.5 cm set‑up. The exact steady
  state has u = 0, because the curl of τ/h is zero.
- 12 h run; spin‑up seiches damped by friction.
- Metrics: `max|u|` and `mean|u|` at the end, and the plane‑fit residual of ζ.

**Test‑case creation (W6; first generation done 2026‑10‑31, needs regeneration — see item 10).**

1. **Location (D5).** Put the cases under
   `test/deltares_testbench/data/cases/e02_dflowfm/f600_ibm/`. Follow `HOW_TO_DVC.md`:
   - each case `cNN_<name>/` gets `input/` and `doc/`; add `reference_lnx64/` and
     `reference_win64/` once results pass §8;
   - run `dvc add` per folder, `dvc push`, then `git add -f` the `.dvc` files;
   - add a family‑level `f600_ibm/doc/` with `functionality_report.tex` and
     `chapters/testcases.tex` (pattern of `f040_subsidence/doc`);
   - per‑case `doc/` contains `casedoc.tex` and `chapters/case_text.tex` (pattern of
     `f004_bottomfriction/c080_chezy_uniform/doc`).
2. **Case list.**

   | Case | Plan ID | Solid applied as | IBM |
   |---|---|---|---|
   | c01_channel_aligned | I1 | `DryPointsFile` polygon (z = 1), banks on grid lines | off |
   | c02_channel_aligned_ibm | I1b | `Cutcelllist`, banks on grid lines | on |
   | c03_channel_oblique_staircase | I2 | `DryPointsFile` | off |
   | c04_channel_oblique_cutcell | I3 | `Cutcelllist`, `Baorgfracmin = 0.1` | off |
   | c05_channel_oblique_ibm | I4 | `Cutcelllist` | on |
   | c06_channel_oblique_ibm_parallel | I5 | as c05; `dimr.xml` `<process>0 1</process>` + `DFM_COMM_DFMWORLD`; TestBench partitions with `--partition:ndomains=2:icgsolver=6` (pattern `e02_f014_c001`) | on |
   | c07 / c08 / c09_annulus_{staircase, cutcell, ibm} | I7 | `DryPointsFile` / `Cutcelllist` / `Cutcelllist` | off / off / on |
   | c10_lake_at_rest_ibm | I8 | `Cutcelllist` | on |
   | c11_wind_setup_aligned | I9 floor | `DryPointsFile`, basin edges on grid lines | off |
   | c12 / c13 / c14_wind_setup_{staircase, cutcell, ibm} | I9 | as above | off / off / on |
   | c15_wind_setup_ibm_tangential | I9 | `Cutcelllist`, `ImmersedBoundaryTangentialCorrection = 1` (runnable only after W7; rejected until then, F5) | on |
   | I6 refinement variants | I6 | same generator, other `dx` | nightly |

3. **Generator.** Write a deterministic Python generator `f600_ibm/doc/generate_cases.py`
   (numpy + netCDF4, both in the TestBench venv) that produces all inputs and case documents from
   the parameters in §7.2. It writes:
   - a UGRID‑1.0 net (`mesh2d_*`, 1‑based connectivity, counter‑clockwise faces, as in
     `f011_wind/c030` `windcase_net.nc`);
   - solid polygons (`.pol`, *inside = solid*), the `Cutcelllist` `.lst`, boundary `.pli` and
     `.bc` (constant time series per support point);
   - the new‑format `.ext`, bed and initial water‑level samples (`.xyz`) at all cell centres,
     `.xyn`/crs `.pli`, a compact `.mdu` and `dimr.xml`.

   Add a `README.md` mapping the plan IDs to the cases. Inputs are never edited by hand:
   regenerate, then `dvc commit`.
4. **Input conventions, checked against the current kernel.**
   - `[geometry] IniFieldFile` is **deprecated** (`fm_deprecated_keywords.f90:32`). Put the
     `bedlevel` and `initialWaterLevel` `[Initial]` blocks (`dataFileType = sample`,
     `interpolationMethod = triangulation`, `locationType = 2d`) in the `[external forcing]
     ExtForceFileNew` file. The old `waterlevel` quantity name is deprecated
     (`unstruc_inifields.f90:1025‑1028`).
   - `BedlevType = 1`; bed samples at **all** cell centres of the box, including the solid
     (smooth bed for I1–I7, I9; +10 m bank top inside the solid for I8).
   - `[geometry] Conveyance2D = -1` in **every** case. The FM default (1) is rejected with
     `BedlevType = 1` (F4: c02 stopped with "bed-level type and conveyance type do not match").
   - Uniform wind: `[Meteo] quantity = windx/windy`, `forcingFileType = uniform` (pattern
     `f011_wind/c030_comp_uniform_standard`); `[wind] ICdtyp = 1`, `Cdbreakpoints = 0.0012`,
     `Rhoair = 1.2`.
   - The IBM cases use the keywords of §5.5, which exist only after W1:
     - `ImmersedBoundary`, `ImmersedBoundaryMinAreaFrac`, `ImmersedBoundaryTangentialCorrection`;
     - `[output] Wrimap_immersed_boundary`.
5. **Geometry choices.**
   - *Open boundaries:* the boundary polylines span the whole domain edge, including the solid
     part. This replaces the §5.1 rule "polygon crossing an open boundary ⇒ error": cut boundary
     links are allowed, because continuity uses the cut `wu`. Cells next to open boundaries are
     excluded from ghost stencils.
   - *Oblique channel:* offset the centreline so that neither the bank/boundary intersections
     **nor any interior point of a bank** coincides with a net node. The first generation used
     y₀ = 310 m: the boundary intersections were clear, but the banks y = 60 + (43/80)·x and
     y = 560 + (43/80)·x pass exactly through 2, 4 and 6 nodes at dx = 50, 25 and 12.5 m, which
     triggers F1. **Use y₀ = 311 m** (banks at 61 and 561 m): verified node‑free at all three
     resolutions. The generator must assert that no lattice node lies within 1e‑6·dx of any
     non‑axis‑aligned solid edge. The exact‑node degeneracy stays covered by I1b, U11/U12 and
     U31.
   - *Annulus:* open the ring north of the centre by removing net cells, giving a discharge inflow
     on the east face and the analytical ζ(r) outflow on the west face, so no periodic boundary is
     needed (A6). The removed strip must be **wider than 2 cells**. A pre‑implementation trial with
     a 2‑cell strip (4 m at dx = 2 m) gave `Boundary link … already claimed` and **0** open
     outflow cells: the inflow polyline claimed the outflow links. Use ≥ 4 cells and verify
     `nr of open bndcells` for both boundaries in the `.dia` file.
     **The first generation deviated:** it closed the gap with two solid "gap" polygons and built
     the banks from 8 inner and 8 outer sector polygons (18 polygons) to stay below the 100‑vertex
     limit. The polygons share edges, which `cutcelwu` does not support (F3): the c08 scratch run
     had 97 active cells entirely inside the solid. Their straight radial edges also lie on the
     45°/135° diagonals through the lattice origin, so they pass through net nodes (F1). Until
     W3b tasks 3 or 7 are done, the annulus cases are **not valid**. After W3b: one polygon per
     bank (inner disk, outer region via union of overlapping pieces or one polygon once the vertex
     limit is fixed), and the gap made by removing net cells as specified above.
   - *Basin:* solid = four half‑plane quadrilaterals outside the rotated rectangle (no polygons
     with holes). The half‑planes overlap, which is safe away from the fluid, but each corner cell
     of the rectangle is cut by two polygons and keeps only the last cut (F3; 6–8 cells per case).
     Valid once W3b task 3 (union clipping, or detection with an error) is done. Moving the
     corners onto lattice nodes is not practical at tan β = 43/80: all four corners land on
     nodes only if both side lengths are multiples of 25·√(80² + 43²) ≈ 2270 m at dx = 25 m.
6. **Known limitation of the existing cut‑cell code (must be handled in W0/W3).** In a
   pre‑implementation trial with the current Release build, `Cutcelllist` crashed
   (SIGSEGV, `forrtl 174`) for a polygon with **more than 100 vertices**. That is the branch that
   calls `split_pol(2, 2, 100, 100)` in `cutcelwu.f90:98‑100`. A 90‑vertex disk ran. Options:
   - fix the `split_pol` path (an existing bug; separate small PR with a unit test); or
   - limit the generator polygons to ≤ 100 vertices per polygon and split curved banks into
     several polygons (the annulus outer bank as 8 sectors already does this; the inner disk needs
     ≥ 2 pieces).

   Decide in W0. The IBM geometry module itself must not have a vertex limit.
   **Review 2026‑10‑31:** splitting curved banks into several polygons is **not** a safe
   work‑around, because `cutcelwu` cuts one polygon at a time (F3). Fixing the `split_pol` path is
   now W3b task 7 and the preferred option.
7. **Pre‑implementation smoke‑run results** (non‑IBM variants only; Release build; for planning,
   not as references):

   | Case | 2D cells | Mean Δt | Wall time |
   |---|---|---|---|
   | c01 aligned (staircase) | 2160 | 11.7 s | 3.5 s |
   | c03 oblique staircase | 2400 | 7.4 s | 5.1 s |
   | c04 oblique cut cells (`Baorgfracmin = 0.1`) | 2582 | **1.0 s** | **32 s** |
   | c07 annulus staircase | 1904 | 7.6 s | 1.9 s |

   The existing cut cells reduce the mean Δt by ≈ 7× in the oblique channel. This confirms the
   small‑cell CFL risk (§9): report the IBM Δt against c03/c04, and calibrate D3 (φ) in W6. All
   cases are fast enough for CI.
8. **Metrics script.** Write `f600_ibm/doc/verify_metrics.py` for the §7.2 metrics. It needs only
   netCDF4 and numpy. Add a `--geometry` mode that reads the map file (`mesh2d_flowelem_ba`, face
   bounds) and the case metadata and reports active cells lying entirely in the solid and cut
   cells whose area fraction differs from the analytic wet fraction (the check used for F3).
9. **TestBench wiring.** Once references exist, add the `<testCase>` entries in a new include,
   wired into `configs/dimr/dimr_dflowfm_lnx64.xml` (and win64), plus c06 in the parallel
   config.
10. **First generation and smoke runs (2026‑10‑31, Debug build).**
    - `f600_ibm/doc/generate_cases.py` writes c01–c15 (I1–I9) and c16–c33 (I6 at dx/2 and 2·dx
      for the oblique channel, the annulus and the basin), with input and doc folders and the
      family doc. Structural checks pass (UGRID connectivity and orientation, sample counts,
      ≤ 100 vertices per polygon, MPI `dimr.xml`). DVC pointers are staged locally, not pushed.
    - c05 (I4) stops in IBM initialisation: "wet link face could not be recovered" (F1). After F1,
      F2 is expected on the open‑boundary links.
    - c02 (I1b) passes the IBM geometry build but stops on `Conveyance2D` (F4).
    - c08 (I7 cut cells, IBM off; scratch copy with `Conveyance2D = -1`, 3 min) runs, but has 97
      active cells entirely inside the solid (F3).
    - Before `dvc push`: regenerate with items 4–5 applied, rerun c01–c15, then follow item 1.

The `<path version="DVC">` convention is used as in `dimr_dflowfm_parallel.xml:489`.

**TestBench checks (regression).**

- `mesh2d_s1`, `mesh2d_ucx`, `mesh2d_ucy`, `mesh2d_ucmag`: `toleranceAbsolute = 1e‑5`.
- `mesh2d_ibm_*` (I4–I6): `1e‑10` for static fields.
- his `waterlevel`, `x_velocity`, `y_velocity`, `cross_section_discharge`: `1e‑5`.
- Cumulative discharge: `toleranceRelative = 1e‑7`.

Tolerances are tighter than the 1e‑4 of `c080_chezy_uniform` because the runs are short and
deterministic. Loosen them only if platform differences show up.

**Analytical acceptance metrics.** TestBench compares to references only. Computing analytical
errors in TestBench is not verified (A5). The metrics are therefore produced by a versioned script
`doc/verify_metrics.py` per case (xarray/netCDF4). The script is run during review and in a nightly
job, and its output table is stored in the case `doc/`. All metrics use the last map time, over the
evaluation region `R` = cells whose centre has 500 m ≤ x ≤ 2500 m (excluding inflow/outflow
transients):

| Metric | Definition |
|---|---|
| Depth error | `E_h = ‖h − 4‖₂,R / 4` and `‖·‖∞,R` (h = s1 − bl at active cells) |
| Depth uniformity | `CV_h = std_R(h) / mean_R(h)` |
| Centreline | Linear interpolation along y = y₀ + x tan β; `E_h,cl`, `E_u,cl` = relative L2/L∞ of h and \|u\| |
| Near‑bank tangential velocity | In the first cut/fluid cell row of each bank: `E_t = ‖u_c·t − 1.25‖₂ / 1.25`, t = (cos β, sin β) |
| Bank normal velocity (reconstructed) | `max \|u_c·n_b\| / 1.25` over cut cells (I3 vs I4; ~1e‑14 only if the projection option is on) |
| Momentum budget (I4) | Over the evaluation region `R` between cross‑sections a and b: `F_drive = g·Σ_R A·h·(ζ̄_a − ζ̄_b)/L_s` (section‑averaged ζ, boundary form, avoids local gradients); `F_fric = g·Σ_R A·\|u\|·u_s/C²`; `ΔM` = momentum‑flux difference across a and b (from section discharge and velocities, ≈ 0 in uniform flow). Residual `R_mom = \|F_drive − F_fric − ΔM\| / F_drive` = spurious bank force fraction. |
| Pressure‑gradient consistency (I4, I7, I9) | On links next to cut cells: `E_grad = \|Δs1·gdxi_used/g − ∂ζ/∂n_analytic\| / \|∇ζ\|`, using the wet‑centroid and `d_n` map fields |
| Spurious velocity (I8, I9) | `max \|u_c\|`, `mean \|u_c\|` over the basin at the final time |
| Bank leakage (flux) | `Σ_cut \|net continuity residual\|` checked from his volume error plus `Q_in − Q_out`. Structurally zero: no link exists through the segment. |
| Mass conservation | his water balance (A7): `\|ΔV − ∫(Q_in − Q_out)dt\| / V` at the final time |
| Steady state | `max_R \|s1(t_end) − s1(t_end − 1 h)\| / 3600 s` |
| Direction error | `mean_R \|atan2(ucy, ucx) − β\|` |
| Observed order (I6) | `p = log₂(E(2Δ) / E(Δ))` for E_h and E_t |
| Δt impact | Mean Δt of I4 vs I2/I3; % steps limited by cut cells (from `dtcell`) |
| MPI (I5 vs I4) | `max \|s1_par − s1_ser\|`, `max \|uc_par − uc_ser\|` |

---

## 8. Validation and acceptance criteria (staged)

The thresholds below are **initial targets**. They are calibrated in W6 as follows:

1. Run I1 and record FM's floor (`E_h^I1`, `E_t^I1`, mass error, `R_mom^I1`). For I9, the floor
   is the aligned (β = 0) basin with banks on grid lines, which must give `max|u|` at solver
   tolerance.
2. Set the absolute thresholds to `max(target, 3 × I1 value)`.
3. Freeze them in the case `doc/` together with the measured values.

Relative thresholds (IBM vs baselines) are not loosened without a review decision. Second‑order
accuracy and machine‑precision conservation are **not** claimed. Conservation is required only
relative to I1's solver tolerance.

**Stage 0 — no regression (gate for every PR)**

- The full existing FM TestBench suite and unit tests are unchanged. With IBM off, outputs are
  bit‑identical (verified on a sample of existing cases, including one `Cutcelllist`‑free and one
  MPI case).
- I1b = I1 within 1e‑10.
- IBM‑off runtime overhead of the `furu`/`advec` hooks < 1 % on a standard 2D case.

**Stage 1 — slice 1 (first merge: W1–W6, including M1 step 1, M2, M3)**

| Metric | Target |
|---|---|
| Cut geometry (W3b) | For every IBM and cut‑cell case: no active cell entirely inside the solid; every cut cell's geometric area fraction equals the analytic wet fraction to ≤ 1e‑10; all wet faces recovered (`verify_metrics.py --geometry`). |
| Runs to steady state | I4 completes without Δt collapse. Steady‑state drift < 1e‑7 m/s. Mean Δt(I4) ≥ 0.25 × mean Δt(I1) with φ = 0.1 (report if lower). |
| Mass | Relative water‑balance error of I4 ≤ max(1e‑9, 10 × I1). |
| Reconstruction (M3) | Frozen uniform tangential flow reconstructed in cut cells to ≤ 1e‑10 relative (model‑level U27). max \|u_c·n_b\| / 1.25 in I4 ≤ 0.1 × the I3 value (projection off). |
| Momentum budget | R_mom(I4) ≤ max(1 %, 3 × R_mom(I1)) and ≤ 0.5 × R_mom(I3). |
| Pressure‑gradient consistency | E_grad on links next to cut cells, in I9 and I7: ≤ 0.3 × the I3 value (M1 step 1 removes the normal part; the tangential remainder is accepted until stage 2). |
| Wind set‑up (I9) | max \|u\|(IBM step 1) ≤ 0.3 × max \|u\|(I3) and ≤ 0.3 × max \|u\|(staircase); ζ plane‑fit residual ≤ 5 % of the total set‑up. |
| Lake at rest (I8) | max \|u\| ≤ 1e‑8 m/s after 6 h; no cells dry because of bank‑top bed samples. |
| Annular (I7) | Superelevation ζ(r_outer) − ζ(r_inner) within 30 % of Eqs. 23–24 and closer than staircase and I3. E_vθ near both banks ≤ E_vθ(I3). |
| Depth uniformity | CV_h(I4) ≤ 0.5 × CV_h(I2) **and** ≤ 1 %. |
| Depth error | E_h,L2(I4) ≤ 1 %, E_h,∞(I4) ≤ 3 %. |
| Centreline | E_u,cl,L2(I4) ≤ 2 %. |
| Near‑bank tangential | E_t(I4) ≤ 0.5 × E_t(I2) and ≤ E_t(I3). Absolute target ≤ 5 %. |
| Direction | mean error ≤ 1°. |
| MPI | I5 vs I4: ≤ 1e‑6 m and ≤ 1e‑6 m/s (solver‑tolerance level); geometry fields identical. |
| Non‑Cartesian | U3, U4, U6 and the config error tests pass; message names the criterion. |

**Stage 2 — slice 2 (W7, W8, W8b)**

- M1 step 2 (if stable per W7): I9 max \|u\| ≤ 0.1 × I3; E_grad ≤ 0.1 × I3. If not stable, the
  stage‑2 targets are evaluated with step 1 only and Checkpoint E decides.
- E_t(I4) does not get worse versus stage 1.
- I6: observed order p ≥ 0.8 for E_h and E_t (first‑order‑consistent), with the error decreasing
  monotonically.
- I7: E_h,L2 and E_vθ,L2 ≤ the staircase and I3 errors at the same resolution, with ζ(r)
  superelevation sign and magnitude within 20 % of Eqs. 23–24 in the evaluation sector.
- The I6 observed order is reported for I4, I7 and I9. Lmax near banks must not drop below
  first order. The paper's HCG1 shows this drop; it is the signature of an uncorrected pressure
  gradient.

**Stage 3 — later**: partially implicit pressure correction or Strategy 3, aiming at p ≈ 2 in
the I7 L2 and Lmax norms as in paper Table I. This stage claims it only if measured.

**Ways to fail.**

- If I9 or I7 do not improve on I3 after M1 step 1, the remaining tangential term dominates. Then
  W7 (step 2) becomes the priority, ahead of the ghost fill.
- If W7 is unstable, go to Checkpoint E (§10).
- If I4 does not beat I3 but I9 does, check M2 (bed) and M3 (reconstruction) with the I8 and U27
  diagnostics before adding ghost machinery.

---

## 9. Risks, unresolved questions, fallbacks

**Decisions required before coding**

| ID | Decision | Recommendation |
|---|---|---|
| D1 | Reuse `Cutcelllist` as the IBM polygon input vs a new `ImmersedBoundaryFile` | Reuse for the POC (no second geometry pipeline). Add the dedicated key when moving banks need an IBM‑owned cut. |
| D2 | Interpretation of "β = tan(43/80)" | tan β = 43/80 (β ≈ 28.26°). |
| D3 | Area floor φ default | 0.1, and calibrate in W6 (paper reports stable cells down to 1e‑5 with ADI; FM's explicit CFL cannot afford that). |
| D4 | Which Cartesian grids to accept | Axis‑aligned uniform (dx ≠ dy allowed). Reject rotated and non‑uniform for now. |
| D5 | Location of new test cases | **Decided:** `test/deltares_testbench/data/cases/e02_dflowfm/f600_ibm`. Still open: which config XML includes them (add once references exist). |
| D6 | Scope of M1/M2 overrides: IBM‑local (`gdxi`/`acl_wet` only in momentum hooks) vs overwriting global `dxi`/`acl` | IBM‑local for the POC (no side effects on transport, walls or the weights of uncut cells). Revisit for W14. |
| D7 | Which `iadvec` and `BedlevType` values to support with IBM | **Decided:** `BedlevType = 1` (cell‑centre bed, required for morphodynamics) and `iadvec = 33`; reject others. |
| D8 | Acceptance of a partially implicit pressure correction that changes the `s1` matrix structure (if W7 fails) | Not part of the POC. Escalate at Checkpoint E with the W7 evidence. |
| D9 | M1/M2 on open-boundary links next to cut cells (F2) | **Chosen for the POC:** keep existing `dxi`/`acl` on boundary links; do not mirror virtual-cell centroids. Implemented; add/retain focused regression coverage. |
| D10 | Several `Cutcelllist` polygons cutting one cell (F3) | **Chosen for the POC:** IBM union clipping; implemented in `cutcelwu` with order-independent link-aperture reconciliation and an IBM-specific bypass of stale per-polygon link cleanup. c09, c24 and c27 now initialize. The legacy non-IBM path is unchanged; formal U33/geometry-verifier coverage remains. |

**Can be deferred**: dedicated IBM polygon file; rotated grids (global rotation θ fitted from link
directions — the lattice test generalises with a rotation); non‑uniform rectilinear grids (bilinear
stencil generalises); immersed partial/no slip via pseudo‑walls; 3D; cell merging.

**Risks**

| Risk | Impact | Mitigation / fallback |
|---|---|---|
| Small cut cells limit Δt (explicit advection CFL `setdtorg`) | Slow runs or instability | φ floor (existing `Baorgfracmin`); report % limited steps. Fallback: cell merging (paper‑like area‑weighted coupling of a small cell with its largest neighbour); or exclude IBM cut cells from the CFL check if `ja_timestep_*`‑style options allow — needs a stability study first. |
| Floor alters the effective planform area | Small mass‑consistent bias (area error) | Report `area_deficit`; refinement study I6. |
| Small-cell merging (`ImmersedBoundaryMergeAreaFrac > 0`): merged cell's storage is not transferred to the target (`ba` of the merged cell = 0) | Volume bias of about 0.16 % of the target's area in c05 (0.29 m² of 182 m²) | Accepted for the POC; quantify in a mass-balance check. |
| Small-cell merging under morphodynamics: moving banks change the set of merged cells, so the rewiring and the target's wet polygon must be recomputed at every geometry update | Topology must be rebuilt, or the overlay recomputed, on each bank move. `ndx`/`lnx` are sized at init. | Decided 2026-12-11: re-select merges on every accepted bank move. Steps and anchors are in §9.3.1. |
| Merged target's `ba` may exceed its full area (merged area is added to the polygon) | Unverified | Check `ba ≤ ba_full` in the 8 h run; add a unit check if needed. |
| Several small cells merging into one target (group logic) | Untested | Add a unit test for a two-source group before relying on it. |
| `cutcelwu` behaviour differs from the IBM geometry (snap rules, `BAMIN`, `ba` vs `numlimdt_baorg`) | Cross‑check failures | Align snap tolerance. If impossible, IBM overwrites `ba`/`wu` from its own geometry (one assignment loop) and the cross‑check becomes informational. |
| Pressure‑gradient inconsistency at cut cells (`s1` at wet centroid, `dxi` from uncut centres) | **Dominant** near‑bank error: spurious force along the bank. Hidden by the §4.1 test. | M1 step 1 in slice 1 (implicit, structure‑preserving). M1 step 2 explicit with a stability study (W7). Exposed by I7, I9 and `E_grad`. Fallback: partially implicit (D8) or Strategy 3. |
| M1 step 2 unstable (as the paper found for explicit corrections) | Tangential remainder of the gradient error stays | Limiter, Δt/θ sweep; if still unstable, Checkpoint E decision. The step‑1‑only result remains valid and is reported. |
| `d_n` very small for sliver cut pairs | Stiff link, large `fu` | Clip `d_n ≥ 0.25·dx`, plus the area floor; counted in diagnostics. |
| Wet‑polygon Perot weights interact with `Perot_weight_update` or other reconstruction options (`reconst2nd`, `Perot_type`) | IBM weights silently overwritten | Reject incompatible options with IBM (validated in W1); A9 confirms which arrays use the weights. |
| Global `dxi`/`acl` kept uncut for transport and diffusion | Scalar diffusion near banks is inconsistent with the momentum change | Documented limitation (D6); W14 later. |
| Cut‑cell bed sampled at the uncut centre `xz` inside the solid (`BedlevType = 1`) | Wrong `bl`/`bob` and `hu` near banks (bank top) | M2 in slice 1 (re‑evaluate at the wet centroid); I8 tests it with a +10 m bank top. |
| Existing `Cutcelllist` crashes for polygons with > 100 vertices (pre‑implementation trial; `split_pol` path in `cutcelwu.f90:98‑100`) | Curved or real banks with many vertices abort at initialisation | W0: reproduce in Debug, then fix (separate PR + unit test) or split polygons to ≤ 100 vertices. IBM geometry itself has no vertex limit. |
| A1/A2 wrong (solid cells are present / stencils read them) | Ghost storage design changes | W0 spike before W7; the module API hides the storage. |
| MPI geometry mismatch (A3) | Inconsistent `ba` across ranks | Test I5 plus an assertion in `ibm_crosscheck` comparing `ba` after `update_ghosts`. |
| Restart | IBM changes `ndx` (solid cells removed) — the same as current `Cutcelllist` | A restart is valid only with the same mesh and polygon. Detect `ndx`/`lnx` mismatch (existing restart reader behaviour) and document it. No new restart fields. The current implementation re‑applies the wet‑bed fit after reading the restart (F9); harmless for hydrodynamics, but it would overwrite morphological bed changes. Skip it when `bl` comes from the restart file. |
| IBM geometry trusts the `cutcelwu` polygons (W3 deviation) | Wrong cut polygons pass the cross‑check silently (F1, F3) | W3b task 6: independent recomputation of cut‑cell wet areas; integrated tests U31–U35; `verify_metrics.py --geometry` gate in stage 1. |
| Solid polygons that touch or share edges, or pass through net nodes (generated and real banks) | Missing faces, cells inside the solid left active, or initialisation errors | IBM union clipping handles multiple polygons; the annulus generator keeps adjacent outer wedges slightly overlapped on the solid side and pads its opening mask. Validate general bank layouts with U31–U36 and the independent geometry verifier. |
| Unimplemented keywords accepted | A case looks like it tests a feature that does nothing (c15) | Reject them until implemented (F5). |
| Integrated cut-cell coverage is incomplete | Failures in the full path reach model runs first | U31–U35 cover in-memory cut-mask, virtual-boundary metric, union-clipping, tolerance/weight, and multipart polygon crossing regressions; U36 and the independent geometry verifier remain. The full initialization chain is still untested. Smoke‑run c05, c09, c14 and c06 in every W3b/W4 review. |
| Analytical metrics outside TestBench | Risk of drift | Nightly job plus stored metric tables; promote to a TestBench check if a custom comparer is acceptable. |

**Moving‑bank follow‑up (design only)**:

1. `ibm_rebuild(polygon)`: restore `wu = wu_full` and `ba = ba_full` for affected cells, recut
   locally (k‑d tree query on the changed polygon bounding box), recompute fractions, weights for
   affected cells only (`setlinktocenterweights` is global today — needs a local variant) and
   ghosts.
2. Remap state: conservative volume redistribution for cells whose fraction changes. Newly wet
   cells take neighbour‑averaged `s1`; newly solid cells give their volume to neighbours. Keep
   `vol1` and the balance.
3. Bank erosion couples to `mesh2d_ibm_tangential_velocity`, normal and segment length per cut
   cell (shear via the near‑bank velocity and log law). The morphology interface is a separate plan.

The POC prepares for this by owning `wu_full`/`ba_full` and a single build entry point, and by not
storing geometry in restart files.

### 9.1 Flooding, drying and morphology: challenges and decisions (2026‑11‑11)

Status: the static-bank, fixed-water-level path is tested at 1 h and 8 h (c05). Nothing below is
tested yet. Each item is a question the design has to answer before it is extended.

**Flooding and drying**

| Challenge | What the current code does | Decision needed |
|---|---|---|
| Overtopping of banks | The IBM wet polygon is impermeable at every water level. Water cannot cross a bank even when `s1` is above the bank crest. | Accept for POC (bank crest above the maximum water level). Otherwise a flux path over the bank must be designed. |
| Wetting and drying of partly wet cut cells | Storage is `ba` (fixed by geometry, clamped at `Baorgfracmin · ba_full`). Flow area is `hu · wu`, so the edge wet/dry state follows the existing `hu` threshold. The IBM widths `wu` do not change with the water level. Not verified for cut cells. | Test a cut cell that dries and wets again, with a sliver edge. Decide whether the existing threshold is enough. |
| Merged cells have no head | Merged cells are inactive (`kfs = 0`), so `s1` of S is not solved. The target carries the head for the whole group. | Accept (the group shares one head). Check that a dry target does not leave an active rewired throat with no storage. |
| Bed mismatch across a rewired throat | The target's storage uses its own centre bed. The rewired link keeps the original S–X bed. For a sloped bank, the throat can sit below the storage bed. | Choose a rule: a bed for the group (for example the minimum over the group), or reject merges when the bed difference exceeds a threshold. |
| Volume below the bed of a merged cell | S's storage is dropped (about 0.16 % of the target area in c05). Water below the bed of S is also not counted. | Quantify it in a drying test. Decide if a mass-balance check is required. |
| No drying case | c05 is a steady channel and does not dry. | Add a drying or flooding case (bank toe and a tidal or ramped stage) before merging is used with real water-level changes. |

**Morphology**

| Challenge | What the current code does | Decision needed |
|---|---|---|
| Bed change alone | Correction (2026-11-30): `bathyupdate` applies `blinc` to `bl` for `BedlevType = 1` and updates `bob`; it does not call the initial IBM wet-bed plane fit. The merge set depends on planform wet fractions only, so bed change alone does not change the set. The throat bed of a rewired link still comes from the original pair. | Verify that morphology uses the correct wet area and sediment inventory; do not overwrite evolved `bl` with a fresh initial-bed fit. Document or improve the throat-bed approximation. |
| Bank movement changes the merge set | Each bank move changes the wet polygon, the merge set, the target polygon and the rewired links. `ndx`, `lnx` and netlinks are sized at init. | | Bank movement changes the merge set | Each bank move changes the wet polygon, the merge set, the target polygon and the rewired links. `ndx`, `lnx` and netlinks are sized at init. | **Decided (user, 2026‑12‑11):** re-select the merges at every accepted bank move (§9.3.1, steps S1–S5). |
| Sediment flux through a rewired link | The flux is attributed to the cells of the link. For a rewired link this is the target's bed area, not S's. Mass is conserved in sum, but erosion and deposition are assigned to the target. | Decide whether this is acceptable for bank erosion (small cells at the toe are the main erosion sites), or whether flux should be split by wet area. |
| Accumulated volume bias | The merged cell's storage is not transferred (§5 storage decision). The bias is small per step, but it may grow over long morphological runs. | Add a total-volume check (water plus bed) over a long run before morphology is switched on. |
| Restart with morphology | The current restart path re-applies the wet-bed fit after reading the restart (F9, `update_ibm_wet_bed_after_restart`). That overwrites morphological `bl`. | Skip the fit when `bl` comes from the restart file (required before morphology). |
| Merge-set stability over time | Historical (static banks): the set was fixed for the run. | Superseded by the re-selection decision above (§9.3.1, S8 acceptance). |

**Decisions to make before morphology is switched on** (in order):
1. **Decided (2026‑11‑11), superseded for bank retreat (2026‑12‑11):** static banks for the static-bank POC. Bank retreat (§9.3) moves banks, and merges are re-selected on each accepted move (§9.3.1).
2. **Decided (2026‑11‑11): keep the threshold merge (24 cells in c05).** Restricting to face 8 is not planned.
3. Bed rule for merged groups and the drying test case.
4. Sediment flux assignment through rewired links.
5. Restart: skip the wet-bed fit when `bl` comes from the restart file.
6. Separate water and sediment mass-balance checks over a long run (§9.2.3).

---

### 9.2 Moving, multilevel banks and morphodynamics: research and proposed plan (2026-11-30)

**Status:** proposal for discussion and approval, not implemented or validated. The earlier
static-bank POC remains a historical baseline. The objective here is to couple flow, sediment,
bed and erodible banks, including banks that become hydraulically active at different stages and
interfaces that form, merge, split or disappear. This is not a commitment to one input format.

#### 9.2.1 What exactly must change?

Distinguish four things that are easily conflated:

1. **Material geometry:** the persistent distribution of bed/bank sediment, elevations and
   properties, including material currently dry or outside the active fluid domain.
2. **Hydraulic exposure:** the wetted portion of that material at the current stage and flow
   connectivity. A bank may become exposed or submerged during a flood without any material
   moving. A high flow does not necessarily mean higher bank shear [L3].
3. **Morphodynamic evolution:** erosion, deposition, transport and possibly slope failure change
   material geometry and inventories. Bank *formation/disappearance* in this sense needs actual
   deposition/erosion, not merely a change of water level.
4. **Solver geometry:** the areas, face apertures, centroids, wall segments and connectivity used
   by FM at a particular update. Lines may be useful reconstructed solver geometry, without
   being the persistent state or the only possible solver interface.

**Physics primer: what makes a bank move?** A useful mental model is to separate the water-side
forcing, the bank's resistance, and the sediment bookkeeping. Flow exerts a spatially varying
boundary shear stress, `tau_b`, on the wetted bank. Where that stress exceeds the resistance of
the material, grains or cohesive aggregates can be detached and carried away. A common empirical
closure is the excess-shear law
`E = k_d max(tau_b - tau_c, 0)^a`, where `E` is normal retreat speed, `tau_c` is a critical
stress and `k_d` and `a` must be measured/calibrated for the material. Stream-power closures
instead relate erosion to excess energy expenditure per bank area. Neither formula is universal:
they represent unresolved material-scale processes, and the result depends strongly on how the
depth-averaged flow model estimates near-bank stress. A free-slip, depth-averaged IBM does not
resolve turbulent wall stress directly; that stress is a closure, not an output to treat as exact.

Stage controls which elevations are in contact with water, but stage alone does not determine
erosion. Higher water may wet more bank and increase or decrease local velocity and shear;
erosion is zero where the bank is dry or below its erosion threshold. For a vertical face of
length `L` and wetted height `H_w`, a uniform retreat speed gives a bulk-volume change
`dV_bulk/dt = E L H_w`. For nonuniform stress, a sloping face or multiple elevations, integrate
the normal displacement over the actually wetted face. Convert that bulk change to solid
sediment with porosity (for constant porosity `p`, `dV_solid = (1-p) dV_bulk`) and assign it
once to documented sediment classes and receiving stores. This is the physical reason a bank
cannot simply be moved to a new line without a water and sediment remap.

Fluvial erosion is only one retreat mechanism. Toe erosion can steepen or undercut a bank until
gravity-driven failure occurs; a stability model compares driving forces with cohesive strength,
friction and effective stresses. Pore-water pressure and seepage alter that balance, and their
response can lag stage, so failure may occur during drawdown or after peak flow rather than at
maximum discharge [L3, L11]. Failed material may remain as a slump block, be transported away,
or temporarily protect the toe. Cohesive and granular banks therefore need different resistance
and failure treatments. Deposition is a separate process: it needs incoming sediment, a
deposition rule and a way to create new material geometry. A stage switch that merely opens a
previously impermeable wall models none of these processes.

The existing bed Exner update accounts for sediment exchanged with a bed elevation; it is not
automatically a lateral bank law. Any bank exchange must enter the same sediment ledger without
double-counting transport already applied by the bed update. Bank erosion, deposition, failure
and remapping are coupled processes, but they are distinct closures and should be activated and
validated one at a time [L4, L8, L12].

The final requirement is stronger than moving the existing polygon: two banks at different
elevations can be simultaneously relevant, and water must be able to reach higher terrain when
the stage permits it. A single depth-independent, impermeable plan-view wall cannot represent
flow over its crest or independent bank positions at two elevations. Turning that wall on/off
at a stage threshold is not a sufficient physical model: it would instantaneously change
connectivity and storage and can create artificial water and sediment fluxes.

**Verified starting point.** The current IBM is a Cartesian, planar cut-cell implementation
derived from solid polygons; `t_ibm_cut_cell` stores representative segment endpoints, a normal,
length and wet area, not an elevation-dependent bank profile
(`K/dflowfm_kernel/prepost/m_immersed_boundary.f90:40-99`). Geometry and merging are constructed
during `flow_geominit` (§2.3); they are not rebuilt as banks evolve. The reference paper [L1]
uses planar boundaries and tests nonmoving banks, so its hydrodynamic results do **not** validate
the proposed bank erosion. `bathyupdate` applies `blinc` to `bl` and updates `bob` for
`BedlevType = 1`, but returns when morphology is disabled and has a separate STM path
(`K/dflowfm_kernel/compute/bathyupdate.f90:43-106`); it is called in `flow_initimestep`
(`K/dflowfm_kernel/compute/flow_initimestep.f90:95`). The existing restart wet-bed fit can
overwrite evolved bed levels (§9.1); treat that as a blocker to restart acceptance.

The actual c06 input is an 8 h, 25 m, oblique, two-rank, flow-only case with `BedlevType = 1`,
`Cutcelllist = solid.lst`, and no sediment/morphology configuration
(`test/deltares_testbench/data/cases/e02_dflowfm/f600_ibm/c06_channel_oblique_ibm_parallel/input/c06_channel_oblique_ibm_parallel.mdu`).
The input bed samples span the box, but that alone does **not** establish sediment inventory in
solid or removed flow cells. The 2011 Delft3D study [L2] demonstrates why moving lines on a fixed
grid are worth testing, including internal banks; it does not establish that FM's current planar
wall already solves overtopping or multilevel banks.

#### 9.2.2 Research: candidate representations

The following comparisons are engineering assessments, not published claims of a complete FM
implementation. Geometry representation and the physical erosion law are separate choices.

| Candidate persistent state | Advantages | Drawbacks and fit to the requirements |
|---|---|---|
| **Explicit moving lines/polygons**, with toe/crest, elevations and material attributes | Direct fit to current clipping and inspectable banks. [L2] evolves separate banks on a fixed grid. Simple prescribed retreat is an excellent first test. | Vertex redistribution, crossings, self-intersection, collisions, splitting/merging and holes need algorithms and conservation. One planar line has one horizontal footprint at all heights. Multiple elevation-tagged lines help describe terraces, but require 2.5D hydraulics and exchange between levels; merely feeding several solid polygons to today's union would block flow instead. New isolated banks need explicit detection/creation. |
| **Bed elevation `z_b(x,y)` / subgrid topography**, with steep-slope or contour-derived banks | Natural input from surveys/rasters and ordinary Exner updates; erosion/deposition can create and remove contours and islands without explicitly moving vertices. Wetting/drying and overtopping can follow topography rather than an infinite wall. [L6] demonstrates stage-dependent subgrid storage/conveyance for a *different* hydrodynamic model. | A single-valued bed cannot resolve overhangs or independent vertical faces at the same `(x,y)`. A coarse cell-average loses steep subcell banks. Contour position depends on the chosen elevation/gradient and interpolation: a shoreline is not necessarily a material bank or an impermeable wall. Subgrid connectivity and calibrated erosion stresses remain necessary. |
| **Level set** `phi(x,y,z,t)` or a finite number of elevation bands `phi_j(x,y,t)` | A signed field has normals from its gradient and naturally permits merging/splitting of existing interfaces; contours may be extracted as segments for clipping. Suitable when morphology changes topology frequently. | Numerical reinitialisation/advection can change enclosed material volume; conservation needs an independent inventory or conservative correction [L5]. A 2D `phi(x,y)` is still a vertically invariant wall; one field per elevation band needs cross-band consistency, elevation-dependent hydraulics and additional cost. A homogeneous field cannot spontaneously nucleate a new island/bank unless a deposition/source mechanism changes it. `phi` alone stores neither sediment volume by class nor bank material strengths. |
| **Conservative high-bed/material fraction**, optionally per elevation band, with geometric reconstruction (VOF/PLIC-like) | A bounded fraction provides a natural volume accounting variable. Reconstructing local interface segments can reuse cut-cell ideas; a conservative fraction plus a distance field is a plausible hybrid [L5, L7]. Deposition can create a new material region if a physically defined source supplies it. | A single scalar fraction does not determine interface orientation, location, number of pieces, height or connectivity; equally filled cells can have very different apertures. Fraction thresholds alone cannot define physically consistent banks. One fraction for the whole column cannot distinguish terraces. Reconstruction on coarse cells and multiple components are nontrivial; numerical mixing and interface normals affect shear. A reconstructed segment is only an approximation and needs a conservation check. |
| **Fine subgrid terrain/material or volumetric columns**, aggregated to the FM grid | Can retain several elevations, material classes, dry bank inventory and evolving features, with stage-dependent storage and face conveyance; can extract local segments where needed. Supports formation/disappearance if deposition is represented. | Memory, data requirements, conservative aggregation, small-cell/connectivity and dynamic lookup-table costs; unvalidated coupling to FM. A height field still cannot represent overhangs, and full 3D occupancy/flow would be much more expensive. Requires explicit closures for vertical bank failure and sidewall stresses. |
| **Bed-only slope/avalanche bank treatment**, no sharp IBM interface | Smallest conceptual baseline: existing bed morphodynamics plus slope-driven redistribution can form and remove banks. Useful comparison for a sharp-interface approach [L4]. | Banks become grid-dependent/diffuse, hydraulic shear at steep faces is poorly resolved, and erosion may depend on mesh spacing and slope limiter. Not equivalent to accurately resolved wall stress or cohesive mass failure. |

**Bank-evolution physics is a separate choice from the geometry representation.** A line,
level set or fraction says where material is; it does not determine how fast it erodes or whether
it fails. These common closure levels answer different questions:

| Physics method | What it represents | What it misses / when it is useful |
|---|---|---|
| **Prescribed retreat or advance** | Moves a known interface at a specified normal speed; swept volume is an exact geometry and ledger oracle. | Not a predictive erosion model. Use first to verify remapping, cell entry/exit, restart and MPI before adding flow feedback. |
| **Excess boundary shear** (`E ∝ max(tau_b - tau_c, 0)^a`) | Hydraulic entrainment once local stress exceeds a material threshold; compact and calibratable. | Needs erodibility and critical-stress data plus a credible bank-shear closure. By itself it does not predict a failure block, pore-pressure lag, or sediment deposition. |
| **Excess stream power / unit discharge** | Uses hydraulic energy expenditure as a proxy for erosive work. | Still empirical and sensitive to how power is distributed over a wetted bank. Not interchangeable with a shear law without recalibration. |
| **Angle-of-repose / slope relaxation** | Redistributes bed material when a noncohesive slope exceeds a stability limit; a practical bed-only baseline. | Usually grid/time-step dependent; cannot represent cohesive overhangs or delayed geotechnical failures. |
| **Limit-equilibrium failure** (planar/wedge or cantilever) | Tests whether a bank profile is stable under gravity, strength, friction and pore-water pressure; couples naturally to toe erosion. | Requires bank stratigraphy/material and groundwater assumptions; failure is often episodic and needs a rule for the failed block. |
| **Coupled hydraulic erosion + seepage + stability** | Resolves feedback among toe retreat, bank shape, infiltration/pore pressure and mass failure [L11]. | More parameters and computational work; a high-fidelity process model is not justified until the simpler exchange and geometry ledgers pass. |

For this project the least risky progression is a prescribed-retreat conservation test, then a
fixed-bank sediment baseline, then one calibrated hydraulic erosion law, and only then a failure
model if the target material and validation data require it. A bed-only slope treatment should
remain a comparison case rather than be described as equivalent to sharp-bank erosion.

**The proposed “fraction of high bed level” deserves a focused test, not immediate adoption.**
Define, for example, `F_j = A(z_b >= z_j) / A_cell` for a stated elevation threshold `z_j`,
with `0 <= F_j <= 1`; this is an *area fraction*, not automatically a solid volume fraction or
an erodibility. For a height-field bed, multiple thresholds and their ordering
`F_(j+1) <= F_j` approximate a vertical distribution; actual volume also needs the elevation
intervals and a lower reference. To determine a bank at that band one also needs an interface
orientation/position and face connectivity, or a finer terrain map. Fractions alone cannot
recover unique geometry: a centre island and a strip at the cell edge can have the same `F_j`
but different apertures. Define which bed material is present, its porosity/classes and how
transport changes it; otherwise a fraction can drift independently of sediment mass.

For comparison, a material occupancy `C_j` in an elevation band represents material volume
divided by the band's cell volume; it is **not** interchangeable with a wet area fraction,
current `ibm_state%area_frac`, or a thresholded centre-bed elevation. A 2D area fraction can
be conservative in a constant-height prismatic experiment, but it does not by itself conserve
the volume of a vertically varying bank. Avoid using `s1` as the datum for persistent material:
changing stage should change exposure, not create/destroy bank sediment.

For a level-set prototype, take `phi > 0` in material and `phi < 0` in water/void; a
zero-contour moving with normal velocity `v_n` satisfies `phi_t + v_n |grad phi| = 0` with
the normal convention stated in the implementation. This kinematic equation is **not**
an erosion law and is not, on its own, a conservative sediment update. Reinitialisation must
not silently alter the material ledger. For a fraction prototype, update material volume
from the same physically defined erosion/deposition exchange and reconstruct the interface
subject to the updated volume, rather than thresholding and discarding the residual.
Independent signed-distance and fraction states require a reconciliation rule and test [L5].

**Critical assessment of the line hypothesis.** For c06 and for reuse of the current polygon
clipping, an explicit segment representation is a pragmatic *adapter* and an explicit moving
line is a very useful baseline [L2]. It need not be the state updated by erosion: a conservative
fraction or terrain may be updated first and segments reconstructed afterward. Nor must all future
solvers materialise global polylines: local interface facets, apertures and volume tables could
be computed directly. Converting every representation into one planar line before updating it
would lose height, topology or sediment information and bias the architecture toward a
limitation we already know is incompatible with overtopping. Compare both options at a decision
gate; do not make a universal line conversion a prerequisite.

#### 9.2.3 Physical and numerical coupling contract

* **Bank law:** start with a prescribed normal retreat/advance to isolate geometry and budgets.
  Then compare a simple excess-shear fluvial erosion law, with an explicit sidewall-shear
  closure and threshold, to an existing FM bed-transport/slope baseline. Near-bank shear from a
  depth-averaged free-slip solution is a modelling closure, not a directly resolved wall stress.
  Parameterise erodibility, critical shear, exposed height, sediment classes and porosity.
  Failure/slump blocks, cohesive stratigraphy, groundwater, vegetation and bank accretion
  deserve explicit later closures; do not claim they follow from IBM geometry [L3, L4, L8].
* **One sediment ledger:** for an illustrative vertical bank with unit normal `n` directed into
  solid, positive retreat `r` into the solid, wetted erodible height `H` and constant porosity
  `p`, a segment of length `L` loses bulk volume `L H r dt` and releases solid volume
  `(1-p) L H r dt`. Apply this once, by class, to suspended load, bed load, near-bank deposit or
  an explicitly modelled store according to the chosen law. Erosion cannot exceed available
  inventory. Deposition must consume sediment from a documented source; deposition into a
  previously water-filled location can form a bank/island. For varying height, properties or
  curved motion use the swept-volume integral, not this rectangular approximation.
  Class-wise domain storage plus boundary exports minus imports must close, accounting for
  porosity and any prescribed external source. Do not count an Exner bed update and a lateral
  bank source twice.
* **Water ledger:** separate fluid volume from sediment solid/bulk volumes; do not add water and
  bed volume and call that conservation. When geometry changes, solve/remap using the old and
  new water-volume curves, including bed displacement and open-boundary fluxes. A retreat
  creates space; it does not instantaneously supply water at unchanged `s1`. An advance
  displaces water and may need a conservative redistribution/continuity response. Document
  the initial state for newly wet areas and dry/material cells, and test closed and open domains.
* **Elevation-aware hydraulics:** calculate stage-dependent wet area/storage and face
  conveyance, including overbank connections, from a consistent geometry. Wetting a high
  terrace activates the relevant exposed interface but does not erase the low bank. Stage
  change alone must conserve material. A two-elevation description is a minimum experiment,
  not proof that arbitrary vertical structures are resolved. Existing planar IBM clipping is
  only a below-crest/impermeable-wall limit; a new hydraulic treatment is needed for overtopping.
  For a single-valued fine bed, the conceptual cell storage is
  `V(eta) = integral_cell max(eta - z_b(x,y), 0) dA`, with suitable connectivity constraints;
  open-face cross-sectional area likewise depends on stage and face topography. These
  integrals illustrate the missing information in one fixed `ba`/`wu` pair, not a claim that
  replacing FM's discretisation with these expressions alone is sufficient.
* **Update transaction:** accumulate transport over the actual morphodynamic interval; apply a
  consistently defined morphological acceleration to **all** coupled bed/bank sediment changes
  or leave it off initially. Limit/substep displacement relative to local cell size and material
  inventory; demonstrate time-step convergence rather than rely on a limiter for conservation.
  At a safe time-loop boundary rebuild geometry, storage/apertures, wall metrics, wet-bed
  information, Perot weights, small-cell merges and affected connectivity from a pristine
  physical mesh. Recompute sediment/flow stencils. Exact hook ordering relative to FM transport,
  `bathyupdate` and `sethu`, including the STM path, requires a code trace/spike before coding.
* **State transfer:** cell/link identity alone is insufficient even when counts do not change:
  wet volumes, `kfs`, `ln`, `nd`, `ba`, `wu`, merge targets and link meaning can change.
  Conservatively transfer water and sediment inventories, initialise newly active velocities and
  handle lost links and merged/unmerged cells; specify momentum treatment and verify lake at
  rest. Existing area floors and dropped/modified merge storage (§0/§2.3) need their own
  accounting; start the first moving test with merging disabled and then test it separately.
  Do not simply re-fit `bl` from neighbours over an evolved sediment bed.
* **MPI and restart:** persistent material must exist even in cells currently removed from the
  flow domain. Define owner/ghost exchange, unique ownership of swept sediment and deterministic
  update/rebuild ordering, including banks crossing a partition. Restart must persist the
  authoritative geometry, material inventory, bed and any accumulated update state; reconstruct
  derived geometry without overwriting evolved `bl`. Compare uninterrupted and restarted runs.
  Initial implementation may be serial, but c06's two-rank check is a required gate.

#### 9.2.4 Proposed sequence and approval gates

**Gate M0 — agree on the physical scope and experiments before code.** Decide whether the first
physical law is bed-only transport, an excess-shear lateral law, or both; specify sediment
fractions, porosity, critical shear, units, boundary sediment fluxes, and whether mass failures
are deferred. Trace the exact FM sediment/bed update, available water/sediment balance outputs,
solid-cell availability, area floors, merge and restart paths. Record limitations and error
messages for unsupported features. Do not present an arbitrary normal retreat as a validated
erosion model.

**M1 — c06-derived fixed-bank sediment baseline.** Keep original c06 unchanged as the
hydrodynamic regression. Create a separately named derivative with explicit sediment and
morphology inputs, reproducible generator/TestBench wiring and reference policy. First run
serial on the same oblique mesh, then two ranks; use an existing FM sediment case to select
verified inputs, not assumed configuration keys. Start with fixed banks, no merge, morphology
factor 1, and a deliberately nonzero, analytically checkable bed-change/transport scenario.
Check that cut-cell bed change is actually applied, bed/sediment balances close, and IBM-off and
zero-transport controls behave as intended. A fixed-bank bed update alone does **not** demonstrate
bank erosion. Solve the restart overwrite and document which FM sediment path is covered.

**M2 — moving-line numerical experiment on c06 geometry.** Below the crest, prescribe a small,
uniform, normal retreat of one straight bank with known constant bank height and porosity.
Use a persistent material inventory on both sides, an explicitly specified receiving sediment
reservoir and a conservative geometric transfer. Rebuild during the run, including at least one
cell entry/exit. Compare swept area/volume with the analytic `L H r t` result for an interior
bank segment; make endpoint treatment explicit. Exercise no motion, reversal/advance with a
real sediment source, restart and serial/MPI partition crossing. Initially no merging; add
merge/unmerge as a separate variant. This is a geometry/budget integration slice, not yet
physics-driven erosion and not evidence for multilevel banks.

**M3 — physics-driven c06 derivative.** Introduce the agreed first erosion/transport law and
sediment exchange, starting with simple uniform material, prescribed constant exposed bank
height and below-crest stage. Include a below-threshold no-erosion control and above-threshold
case; verify predicted retreat and solid-volume transfer against an independent calculation.
Only after fixed-bank, moving-geometry and budget gates pass should it be called a
morphodynamic bank-erosion test. Run the existing c06 MPI configuration as a comparison and
test a geometry update at the partition boundary. Keep realistic failure and accretion outside
the claim unless explicitly implemented.

**Gate M4 — choose multilevel representation using competing prototypes.** Prototype (a)
elevation-tagged interfaces plus consistent subgrid terrain/hydraulic connectivity and (b)
conservative multiband fractions or fine terrain with reconstructed local facets. Include a
bed-only/slope baseline and, if useful, a coupled level-set/fraction reconstruction [L5, L7].
Compare conservation, topology, overtopping, stress closure, complexity, cost, data needs and
sensitivity to grid/band resolution. Select a persistent state and hydraulic coupling based on
results; a line adapter is optional, not the success criterion.

**M5 — multilevel and changing topology.** Construct a channel with a low bank and a higher
terrace at known elevations. Under a low-stage plateau the higher bank is dry and cannot erode;
under a higher-stage plateau, provided connectivity and shear exceed threshold, both applicable
banks can erode; during drawdown the high bank becomes inactive without its material vanishing.
Measure exposed lengths/heights and erosion by band. Include deposition-driven island/bank
creation, erosion-driven disappearance, split/merge and an overtopping/connection event. Provide
an independent material and water balance and refinement study. If the chosen representation
cannot handle these cases, the gate fails; do not substitute a stage-switched impermeable wall.

**M6 — validation and production readiness.** Compare against a published mobile-bed/bank flume
or field case with independently measured flow, stage, bed and bank evolution; identify
calibration vs validation data [L4, L8]. Add relevant physics incrementally. Establish runtime
and memory costs, supported options, reproducible diagnostics and documentation. No production
claim until multilevel topology, restart and serial/MPI consistency pass.

#### 9.2.5 Verification matrix and pass criteria

For each automated test publish parameters, exact initial/final inventories, independent expected
values and residuals. Use double-precision absolute **and** relative tolerances, fixed before
running: for analytic, closed, constant-property unit cases target
`abs(residual) <= 1e-10 * max(reference volume, 1 m3)` per update and cumulatively; for integrated
cases establish a justified solver-tolerance budget and report both cumulative and per-step
residuals. These are proposed gates, not results. Always report area-floor/merge bias separately;
it must not be hidden as sediment exchange.

| Experiment | Observable and required result |
|---|---|
| Fixed-bank zero transport and IBM off/on controls | No spurious bed, bank or sediment-inventory change; original flow-only c06 regression remains unchanged. |
| Straight-wall prescribed retreat and advance | Interface displacement and signed swept solid volume match independent geometry; water and each sediment class close separately. Both erosion and deposition have a documented receiving/source store. |
| Cell crossing, merge/unmerge and partition crossing | No unaccounted water or sediment jump; no stale links or negative inventories; compare owned global sums and interface positions in serial and two ranks, with tolerances chosen from a no-update c06 baseline. |
| Lake at rest with moving geometry | Correct closed-domain water volume and no unexplained momentum spike; examine geometry-change transient separately from solver tolerance. |
| Fixed stage vs changing stage on unchanged terrain | Dry/wet exposure and connectivity change appropriately; material volume stays constant. |
| Two elevation bands, low/high/drawdown | Inactive upper bank has zero erosion below exposure; under high stage it erodes only when wetted and above threshold; lower-bank behaviour follows its own exposure/shear. After drawdown material remains. |
| Creation, disappearance, split/merge | Deposition has a sediment source; erosion has a sink/receiving store; resulting interfaces and connectivity are correct, without inventing mass or needing a pre-existing global line. |
| Restart | Restart immediately before and after a geometry update; compare persistent material, bed, geometry, water/sediment balances and subsequent solution with uninterrupted execution. |
| Refinement and timestep | Repeat with smaller morphology step, horizontal grid and, for multilevel models, vertical-band spacing; report interface-position, sediment-budget and hydraulic errors, and convergence or non-convergence. |

**Concrete multilevel unit oracle:** use two independent 10 m long vertical bank faces with
elevations 0--1 m and 2--3 m, connected by a shelf. For uniform water surface `eta = 0.75 m`,
their exposed heights are 0.75 m and 0 m; at `eta = 2.5 m`, they are 1 m and 0.5 m.
In separate reset experiments prescribe uniform normal retreat `1e-4 m/s` for 100 s, porosity
0.4, no endpoint effects and a receiving store for all eroded solids. Expected solid volumes
are respectively `(0.045, 0) m3` and `(0.060, 0.030) m3`. This is a geometric/exchange
oracle with prescribed retreat, **not** a prediction of shear-driven erosion; the physical-law
test must separately determine retreat from exposure and stress. After lowering `eta` without
further erosion, the upper face is inactive but its remaining material is unchanged.

#### 9.2.6 Sources and what they do (and do not) establish

- **[L1]** Canestrelli et al. (2016), *A mass-conservative staggered immersed boundary model
  for solving the shallow water equations on complex geometries*,
  [doi:10.1002/fld.4180](https://doi.org/10.1002/fld.4180). Planar, static IBM hydrodynamics;
  not a moving-bank validation. Local transcription: [Canestrelli16.md](./Canestrelli16.md).
- **[L2]** Spruyt, Mosselman and Jagers (2011), *A new approach to river bank retreat and
  advance in 2D numerical models of fluvial morphodynamics*,
  [TU Delft repository](https://resolver.tudelft.nl/uuid:c1fd8944-1fc7-4ae6-8850-c4d3d6b8d056).
  Moving bank objects and immersed boundaries on a fixed grid, including internal banks;
  abstract supports a line-based baseline, not FM multilevel overtopping.
- **[L3]** Rinaldi et al. (2008), *Numerical simulation of hydrodynamics and bank erosion in a
  river bend*, [doi:10.1029/2008WR007008](https://doi.org/10.1029/2008WR007008);
  [repository abstract](https://resolver.tudelft.nl/uuid:cb50888d-16cd-4b75-ba24-3786d3938015).
  Hydraulic erosion, groundwater and failure can cause retreat after rather than at flood peaks.
- **[L4]** Parsapour-Moghaddam et al. (2023), *Implementation of a New Bank Erosion Model in
  Delft3D*, [doi:10.1061/JHEND8.HYENG-13206](https://doi.org/10.1061/JHEND8.HYENG-13206);
  [repository abstract](https://resolver.tudelft.nl/uuid:e468a0b3-0eb5-43d7-9eed-ab87a1c5a809).
  Flume comparison with standard and angle-of-repose treatments; not evidence that the paper's
  implementation is already available in this FM IBM.
- **[L5]** Lyras and Lee (2022), *A finite volume coupled level set and volume of fluid method
  with a mass conservation step for simulating two-phase flows*,
  [doi:10.1002/fld.5082](https://doi.org/10.1002/fld.5082). General interface-capturing
  methodology, not a river-bank model; illustrates why conservation needs explicit treatment.
- **[L6]** van Ormondt et al. (2025), *Subgrid corrections for the linear inertial equations
  of a compound flood model*, [doi:10.5194/gmd-18-843-2025](https://doi.org/10.5194/gmd-18-843-2025).
  Stage-dependent subgrid lookup tables and their connectivity limitations in SFINCS; not an
  FM morphodynamic implementation.
- **[L7]** Scheufler and Roenby (2019), *Accurate and efficient surface reconstruction from
  volume fraction data on general meshes*, [doi:10.1016/j.jcp.2019.01.009](https://doi.org/10.1016/j.jcp.2019.01.009);
  [research portal abstract](https://vbn.aau.dk/en/publications/accurate-and-efficient-surface-reconstruction-from-volume-fractio/).
  Fraction-to-interface reconstruction and normals in multiphase CFD; transfer to banks must
  be tested rather than assumed.
- **[L8]** Zhao et al. (2022), *A Review on Bank Retreat: Mechanisms, Observations, and
  Modeling*, [doi:10.1029/2021RG000761](https://doi.org/10.1029/2021RG000761).
  Review emphasising hydraulic/geotechnical controls and collapsed-material feedbacks.
- **[L9]** Asahi et al. (2013), *Numerical simulation of river meandering with self-evolving
  banks*, [doi:10.1002/jgrf.20150](https://doi.org/10.1002/jgrf.20150). Separate bank erosion,
  accretion, slump blocks and cutoff processes; useful example of explicit topology handling.
- **[L10]** Alamy Filho et al. (2012), *Moving beds represented by immersed boundaries:
  numerical experiments using large eddy simulation*,
  [doi:10.4067/S0718-33052012000300010](https://doi.org/10.4067/S0718-33052012000300010).
  Moving-bed sediment/IBM example under LES, not a depth-averaged multilevel river-bank method.
- **[L11]** Darby, Rinaldi and Dapporto (2007), *Coupled simulations of fluvial erosion and mass
  wasting for cohesive river banks*, [doi:10.1029/2006JF000722](https://doi.org/10.1029/2006JF000722).
  Couples hydraulic erosion, seepage and limit-equilibrium stability; demonstrates that their
  feedbacks can change failure timing and mode. Its site-specific results are not a universal
  closure or a validation of FM.
- **[L12]** Midgley, Fox and Heeren (2012), *Evaluation of the bank stability and toe erosion
  model (BSTEM) for predicting lateral retreat on composite streambanks*,
  [doi:10.1016/j.geomorph.2011.12.044](https://doi.org/10.1016/j.geomorph.2011.12.044).
  A model-evaluation reference for composite banks; useful when selecting validation observables,
  not a transferable parameter set for the c06 case.

### 9.3 Step 1: impermeable moving banks with bedload

This is the first implementation slice of §9.2, not a general moving-bank model.
The historical static-bank decision still applies to flow-only runs. The c35
fixed-bank bedload inputs, one-hour zero-transport control, and DVC pointers are
generated by `f600_ibm/doc/generate_cases.py`. The fixed-bank Debug run, with small-cell
merging on (`ImmersedBoundaryMergeAreaFrac = 0.01`), completed 8 h with 0.0869 m maximum
absolute change in `mesh2d_mor_bl` and a maximum flow-element speed of 2.10 m/s (3.5 m/s
without merging); the one-hour zero-transport control finished with exactly zero bed-level change.

#### Implemented prototype

- In `fm_bott3d`, after the regular STM bed update, accumulate morphological time
  once composition, sediment transport and bed changes have started. Try a geometry
  update after at least 120 morphological seconds. Each solid bank has a single
  movable midpoint on the interior segment; endpoints stay fixed. Report midpoint
  displacement normal to the original bank. The shear driver uses mean wet-cell
  `taub` within two grid spacings of the midpoint, weighted by immersed-segment
  length times geometric wet fraction. Cap each midpoint's y displacement at
  one tenth of the grid spacing.
- Reclip against the candidate solids on the original mesh. Measure thin wet polygons
  in local coordinates so a new sliver's centroid stays inside its cell. Install
  the candidate metrics only after checking geometry and the water and sediment
  transfers. Remap connected patches against post-deposition bed levels; preserve
  discharge on retained links and start reopened links with zero discharge.
- Compute the bank source from the unfloored swept area, a 3 m erodible height
  and porosity 0.4. Deposit a uniform thickness within each sweep's receiving
  stencil (previously wet source cell and directly connected wet neighbours),
  weighted by their new storage areas. Credit the initial substrate separately
  for added storage. Report geometric area floor, open-boundary bedload flux and
  the STM area-weighting bias before the first move separately from bank exchange.
- The prototype requires serial 2D Cartesian IBM with merging off (`ImmersedBoundaryMergeAreaFrac = 0`; the guard is lifted by §9.3.1 S6), `BedlevType = 1`,
  one bedload fraction with a mixed bed and constant `MorFac`. No restart reads,
  water-column constituents, dredging, dune avalanching or Morphopol mask.
  The input is the initial geometry, not a moving-bank checkpoint.

#### c35 verification (historical: merging off)

The short runs below used a copy of the generated c35 input with merging off, which
the prototype required at the time. For the merged moving-bank case, use c36 (§9.3.1 S8).
For prescribed motion set
`ImmersedBoundaryBankRetreatRate = 0.0035` under `[numerics]`; for shear-driven
motion instead set `ImmersedBoundaryBankErodibility` and
`ImmersedBoundaryBankCriticalShear`. Leave `ImmersedBoundaryMergeAreaFrac = 0` (merge off, as in these historical runs; the generated c35 now uses 0.01)
and `MorFac = 1`. Use `TStop = 0.6` and `MapInterval = 120 0 2160`
for a short run. To sample every timestep around the first move, use
`TStop = 0.2`, `MapInterval = 60 240 720` and `Wrimap_every_dt = 1`.
Use a critical shear of `1000000` Pa for the no-motion control. The map variable
`mesh2d_flowelem_ba` records only the initial storage geometry.

For the validated eight-hour run, use `TStop = 8`, `MapInterval = 120 0 28800`,
`ImmersedBoundaryBankErodibility = 0.30` kg/(m² s Pa) and
`ImmersedBoundaryBankCriticalShear = 0.1` Pa. The calibration metric for this
run is the faster bank's normal midpoint retreat, not the mean of both banks.

Run the Debug solver in the copied input directory with its Conan run environment
loaded: `OMP_NUM_THREADS=1 dflowfm --autostartstop c35_channel_oblique_ibm_bedload.mdu`.
`ctest --test-dir build_dflowfm_debug --output-on-failure -R '^test_ibm|^test_mdu'`
passed 51/51. The geometry test crosses a cell on a pristine mesh and checks
a 72 m³ independent solid-volume oracle. Another geometry test verifies the
translated centroid of a tiny sliver.

The experiments below were run with merging off (`ImmersedBoundaryMergeAreaFrac = 0`).
Their numbers are not valid for the merged case and must be re-measured on c36 (§9.3.1 S8).

| Debug experiment | Result |
| --- | --- |
| 0.6 h prescribed at 0.0035 m/s | 7.182 m per midpoint, 40 new cells and 80 reopened links, 24,461.175 m² swept, 1.1668 × 10⁸ kg transferred. |
| 0.6 h shear at 0.55 kg/(m² s Pa), 0.1 Pa | 3.198 and 2.752 m at the midpoints, 15 new cells and 30 reopened links. At the first move (242.4 s), independently clipped cell weights and mapped bed stresses predicted 0.124322095 and 0.003172806 m, matching the logged displacements. |
| Disabled and below threshold | No bank movement; all 49 numeric map variables and all 68 numeric history variables matched exactly, including their masks. The restart guard exited with code 1 and a specific `RestartFile` error. |
| 8 h shear at 0.30 kg/(m² s Pa), 0.1 Pa | 23.139 and 17.125 m at the midpoints, 111 new cells and 222 reopened links. The 68,566.862 m² sweep transferred 3.2706 × 10⁸ kg. Peak sampled link speed was 4.65 m/s during startup and 3.55 m/s from hour 5 to hour 8. |

Across the short runs, summed bank mass matched the independent triangular sweep
times 4,770 kg/m² to within 5.2 × 10⁻⁸ relative (including log rounding).
Maximum absolute cumulative remap-water and bed residuals were 6.7 × 10⁻⁹ m³
and 6.2 × 10⁻⁵ kg. The bed ledger includes reserved substrate, boundary bedload
and the separately integrated pre-move STM area bias; the hydraulic open-boundary
ledger is separate. At the first shear move, both independently identified new
faces had exactly zero discharge, then |u| ≤ 0.0055 m/s on the following step.
Sampling every timestep over 240–720 s gave peak link speeds of 5.84 m/s
(moving) and 5.92 m/s (fixed), with minimum timesteps of 1.90 and 1.93 s.

The calibrated run accepted 237 moves. Every reopened link started with zero
discharge. The triangular sweep matched the bank mass within 4.4 × 10⁻⁸ relative.
Maximum absolute cumulative remap-water and bed residuals were 1.49 × 10⁻⁸ m³
and 9.13 × 10⁻⁵ kg. The bed ledger's last update (28,780 s) includes
1.0985 × 10⁹ kg exposed substrate, −4.1983 × 10⁵ kg net boundary bedload and
1,655.716 kg pre-move STM area bias. The solver's area floor added
2,973–3,385 m² of storage area (not bank sediment). The full hydraulic ledger
finished at 6,082,774 m³ with a 261.50 m³ residual (4.35 × 10⁻⁵ of the initial
6,012,989 m³); this includes normal solver and boundary errors, not just remaps.

Higher erodibilities did not pass the eight-hour stability check. At 0.55,
the midpoints retreated 42.323 and 32.841 m, near-inlet scour developed after
approximately 5 h, and sampled link speed reached 48.20 m/s. At 0.36, mean
retreat was 24.387 m, but a newly exposed inlet-side face only 0.27 m wide
reached 28.73 m/s late in the run. Neither setting is a usable calibration.
The 0.30 result is an eight-hour serial c35 result, not a general stability
guarantee. Release c35 is not a valid comparator: the original installed
Release executable fails in its fixed-bank solve, and PETSc did not remove
the divergence. The unchanged c06 input completed 8 h on two MPI ranks.

#### Agreed scope

| Decision | Step 1 |
| --- | --- |
| BE-D0 | Enable retreat only on the morphology path. The new case must use both a `.mor` and a `.sed` file; do not add a separate flow-only case. |
| BE-D1 | Use one bedload-only fraction: no suspended transport or cohesive fraction. Verify that the input selects the bedload transport path; the legacy `bedload` mapping may still use the internal `SEDTYP_SAND` category with `TRA_BEDLOAD`. |
| BE-D2–D4 | The IBM remains impermeable. Only retreat is allowed, driven by excess bed shear sampled at the bank. Every bank may retreat independently where the criterion is met; keep endpoints fixed for the first case. |
| BE-D5 | Deposit the eroded solids into the adjacent wet bed, in the same sediment fraction. Do not create a suspended source or discard the eroded material. |
| BE-D6 | Leave c06 unchanged. Add c35 as a separate c06-derived morphology case, with constant `.mor` `MorFac = 1`. |
| BE-D7 | The input polyline is the initial geometry only; its moved position is not persisted. Refuse restart reads for moving-bank runs rather than combining an evolved bed with the original bank. A guard at initialization for any run with retreat enabled, including before morphology spin-up ends, is proposed. |
| BE-D8 | Use approximately 25 m of retreat in 8 h as a calibration target, not validation. Define the reporting segment and normal-displacement statistic before tuning; fixed endpoints make whole-bank maximum and mean retreat different measures. |

#### Proposed implementation and open choices

1. **Baseline and update point.** Start with c35 in serial, 2D, below crest. The
   fixed-bank c35 baseline now uses `ImmersedBoundaryMergeAreaFrac = 0.01` (the kernel default),
   but the bank-retreat prototype rejects merging (`ImmersedBoundaryMergeAreaFrac` must be 0), so a
   moving-bank case c36 (generated, merging on) follows §9.3.1 (decided 2026-12-11: re-select merges on every bank move).
   Use `[sediment] sedimentModelNr = 4` with `sedFile` and `morFile`. First verify that
   c35 actually executes bedload transport and updates the bed with retreat disabled.
   The STM call chain runs `fm_bott3d` from `step_reduce_transport_morpho` before timestep
   finalization; the legacy `bathyupdate` is not the STM hook. Stage the retreat update
   after the regular STM bed update and before finalization, with the same morphology
   start condition (`time1 >= tstart_user + tmor * tfac`) and bed-update enablement.
   Do not infer eligibility merely because `fm_update_bed_level` was called: its caller
   is outside the start-time guard. Use `dtmor = dts * morfac`, taking `morfac` from the
   STM `.mor` settings. Set the start time unambiguously: FM applies the MDU `Tunit` to
   the morphology start offset (hours in c06), and `BedUpdStt`, if present, overrides
   `MorStt`. Keep the existing morphology timestep limiter unless experiments justify
   changing it; it is not a bound on lateral displacement.
2. **Compute the retreat request.** Split the interface into segments with a known
   wet side. As a first closure, sample cell-centred bed shear `taub` on that side
   as a *proxy* for bank stress. Compare adjacent-cell sampling with a nearby wet
   stencil that avoids cut-cell slivers; document the stencil and the treatment of dry
   banks. With mass erosion flux `E = alpha * max(tau_b - tau_c, 0)`, use normal
   retreat speed `E / (rho_s * (1 - p))`, where `rho_s` is grain density and `p` is
   bank porosity. Advance into the solid by that speed times `dtmor`, subject to a
   geometric displacement bound. Calibrate `alpha` only after verifying the proxy and
   the chosen critical shear `tau_c`; do not treat either as a validated bank law.
   Offset interior points while holding endpoints fixed. Define how offsets join at
   vertices and reject inverted, folded or self-intersecting geometry before committing
   it. If rebuilds are batched for cost, track pending displacement and credit sediment
   only for the sweep actually accepted, never once on request and again on rebuild.
3. **Reclip the mesh and transfer hydraulic state.** First spike an offset that stays
   inside the initial cut cells and another that enters a previously solid cell. The
   latter determines whether enough pristine mesh/connectivity survives initialization
   to update in place. Inventory the affected flow endpoints, adjacency, wet polygons,
   face widths, bed levels, storage and solver arrays. Compare rebuilding from the
   pristine mesh with a fixed superset that retains all candidate cells/links and
   toggles them as the bank moves. A pristine source is needed wherever clipping has
   discarded geometry; that alone does not require regenerating the entire network on
   every step. Prefer the least intrusive approach that passes both crossing tests.
   Do not activate new storage by copying stage unchanged, or initialize every new
   cell dry by default. Compare a conservative local stage solve across connected
   donor and newly wet cells with wetting through the solver from a dry start. For
   either option, account for water drawn from donors, retain existing water and
   momentum where possible, and check the first-step discharge, speed, bedload and
   Courant limit in newly active cells. Define the bed elevation of newly exposed
   material before either experiment. Report any area-floor contribution separately;
   use the actual solver storage relation to close the water ledger.
4. **Deposit the eroded solids and commit.** Compute eroded bulk volume from the
   *actual* swept polygon area and erodible bank thickness (`L * delta_n * H` for
   a straight, uniformly displaced interior segment). Select and document `H`; the
   channel depth does not by itself determine bank thickness. Convert bulk volume to
   solids with `1 - p`, then convert to the receiving bed's storage units using its
   density/porosity convention. Route solids only to connected adjacent wet recipients
   and update the STM bed inventory and hydraulic bed levels consistently, once per
   accepted move. If geometry, a wet recipient or a conservative transfer cannot be
   established, do not commit a partial update. The combined remap and bed deposit
   must close the water and sediment ledgers; include bedload boundary flux and other
   existing STM terms when checking the full-run sediment balance.

#### Verification gates

| Gate | Evidence required before proceeding |
| --- | --- |
| BE-G0 (M0) | Review the update point, connectivity options, wetting and bed initialization, deposition units and recipient rule. Choose the serial geometry strategy and define unsupported-configuration errors before enabling moving banks. |
| BE-G1 (M1) | Generate/register c35 separately, reproduce a nonzero fixed-bank bedload/bed-change baseline, and check the zero-transport control. No new flow-only input and no changes to c06. |
| BE-G2 (serial subset of M2) | Use a prescribed straight-bank offset as a test oracle, not a production erosion law. Check no displacement, an in-cell move, a cell crossing, and swept area/solid volume independent of the implementation. Report local and cumulative water and solids residuals with the §9.2.5 tolerance; confirm no spurious discharge or sediment spike in the newly wet region. Verify that a moving-bank restart read fails explicitly. |
| BE-G3 (first slice of M3) | Below threshold: no motion or bank deposit. Above threshold: independent checks of displacement and solids transfer for one step, then the 8 h c36 run (merging on, §9.3.1 S8) with the calibration metric, budgets and timestep diagnostics. Verify no change on the disabled path, including c06. |

Two-rank comparison, including a partition crossing, follows the serial gates; it is
not implied by c06 already running in MPI. Restart continuation, merging under motion,
advance, overtopping, multilevel banks and production validation remain deferred.

**M2 geometry and water-remap spike (2026-12-10):** `test_prescribed_bank_reclip` restores the
uncut `ba`, `bai`, `kfs` and `wu` snapshots and reconstructs each cell's full polygon
from the retained network-cell nodes before reusing `cutcelwu_ibm_union`. For a straight
bank at x = 12 m, it checks repeat clipping with no motion, an in-cell shift to x = 11 m,
and a cell-crossing shift to x = 8 m. The wet-area increases are 10 m² and 40 m²; for a
10 m bank segment, 3 m erodible height and porosity 0.4, the independently computed
cumulative swept solid volume is 72 m³. The crossed face reopens to its full width.
The pure `ibm_remap_water_volume` helper preserves the 2D `area * max(stage - bed, 0)`
storage relation by applying one additive stage offset across a supplied patch; dry
newly active cells remain dry. The crossing test combines this helper with the changed
cell areas and verifies the local water-volume residual. All 31 IBM geometry tests pass.

This shows the clipping routine can recalculate cell areas and apertures across a cell
crossing when its pristine geometry is explicitly restored. Since then, a solver-time bank
update has been added in the working tree (`ibm_update_bank_retreat` in
`m_ibm_bank_erosion.f90`, called from `m_fm_bott3d.f90`). It is disabled unless the
`ImmersedBoundaryBankRetreatRate` or `ImmersedBoundaryBankErodibility` keys are set, and
it rejects restart files and parallel runs. BE-G1 verified the c35 committed baseline
(merging on; max bed change 0.0869 m, 2560 cells changed) and the zero-transport control (no change).
No TestBench reference exists yet, and conservative transfer of the rebuilt metrics to
the live solver still needs validation before M2 is complete.

### 9.3.1 Small-cell merging under bank motion (decided 2026-12-11, implementation in progress)

**Decisions (user):**
- Option: retreat must work with `ImmersedBoundaryMergeAreaFrac = 0.01` (no merge-off moving-bank copy).
- Merge policy: **re-select merges at every accepted bank move** (cells may switch merged/unmerged as the bank crosses them).
- **Decided (user, 2026‑12‑11): D-S3 = (a).** A newly merged source hands its water and bed mass to its target through the patch remap. A newly unmerged cell takes a volume-conserving share of its target's water and bed mass. Stage is the target's stage, and bed is the cell's own bed level. The alternative (b), the storage-dropped rule, was not chosen.
- Acceptance for the merged moving-bank c36 run: the 8 h run completes; water and bed-mass residuals are within tolerance (§9.2.5); max flow-element speed does not exceed the fixed-bank merged baseline (~2.1 m/s, §9.3) by more than a documented margin; no spurious spike in newly wet cells.

**Why this is not a small change (verified in code, 2026-12-11):**
- Init order: `cutcelwu_ibm_union` ([cutcelwu.f90](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/cutcelwu.f90:839)) clips, installs, then calls `cutcelwu_merge_small_cells` when `ImmersedBoundaryMergeAreaFrac > 0`. `flow_geominit.f90` (~1300–1320, ~1499) then builds metrics, wet link metrics and Perot weights from the merged `ln`.
- The merge rewires topology: `cutcelwu_apply_small_cell_merges` ([cutcelwu.f90:1282](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/cutcelwu.f90:1282)) changes `ln` for links of each source, moves the source's link list to the target (`ibm_node_replace_links`, [cutcelwu.f90:1810](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/cutcelwu.f90:1810)), zeroes `wu` of the shared link, and sets `ba`, `bai`, `kfs` of the source to 0. It also replaces the target's polygon and `ba`/`ba_wet` (`cutcelwu_merge_small_cells`, [cutcelwu.f90:1433](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/cutcelwu.f90:1433)).
- Selection is `ibm_select_small_cell_merges` ([m_immersed_boundary.f90:138](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/m_immersed_boundary.f90:138)): a source is a flow cell with `ba_wet <= frac * ba_full` and `kfs == 1`; it is blocked if it touches another source or a non-2D link.
- `ibm_clip_mesh` ([cutcelwu.f90:861](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/cutcelwu.f90:861)) clips from pristine `netcell` geometry and `ba_full`/`wu_full`, so it does not depend on the current topology. The retreat does **not** restore topology: `ibm_update_bank_retreat` ([m_ibm_bank_erosion.f90:132](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/m_ibm_bank_erosion.f90:132)) reclips, installs, rebuilds link metrics on the current `ln`, and resets only geometry and bed/water state.
- The merge-off guard is at [unstruc_model.f90:1984–1994](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_data/unstruc_model.f90:1984) (`ImmersedBoundaryMergeAreaFrac > 0` rejected for retreat).
- Source cells that become merged must hand their water and bed mass to the target. Source cells that become unmerged must regain area with a defined stage and bed mass. The retreat's patch remap (`ibm_remap_water_volume`) is the candidate mechanism.

**Steps (continue in this order; tick each when done):**
- [x] **S1. Pristine topology snapshot.** Done: `t_ibm_state` gained `ln_unmerged`, `kfs_unmerged`, `nd_lnx_unmerged`, `nd_ln_ptr`, `nd_ln_unmerged`; `cutcelwu_save_unmerged_topology` / `cutcelwu_restore_unmerged_topology` / `cutcelwu_discard_unmerged_topology` in `cutcelwu.f90`. The save runs after the init install and before `cutcelwu_merge_small_cells`. `kcu` is not saved because the merge never changes it. The restore path is not yet exercised (retreat not wired; see S2). Store them in `ibm_state` (or a module-level save). Serial-only path: MPI is rejected for retreat, so ghost sharing is not needed. Anchor: `cutcelwu_ibm_union` at [cutcelwu.f90:839](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/cutcelwu.f90:839).
- [x] **S2. Single merge-apply routine.** Partly done: `cutcelwu_install_merged_mesh(clipped, polygons, during_initialization)` in `cutcelwu.f90` does restore (if a snapshot exists) → `ibm_install_clipped_mesh` → save (first call only) → `cutcelwu_merge_small_cells`. Init now goes through it via `cutcelwu_ibm_union`; the init results are unchanged (IBM/MDU ctest 52/52 pass). Still to do: the retreat must call it (done with S4, since the merge must run on the candidate clip before the budget), and the c05/c35 merged-run comparison. Original step text: Factor out `ibm_restore_topology` (from S1 snapshot) → `ibm_install_clipped_mesh` → `ibm_select_small_cell_merges` (with `ba_wet = clipped%wet_area`) → target polygons via `ibm_merged_wet_polygon` → `cutcelwu_apply_small_cell_merges`. Use it from init (keep the MPI sharing path identical) and from the retreat. Verify init results are unchanged (the c05 merged 1 h run and the c35 merged 8 h baseline in `input_work/`, max speed ~2.10 m/s).
- [x] **S3. Water and bed transfer for merge changes.** D-S3 decided: option (a), conserve through the patch remap (see the decisions above). Treat the change of merged area as one more area change in `ibm_update_bank_retreat`: the new area of each affected cell is its post-merge `ba` (0 for sources, merged-region area for targets). Use the existing patch remap so that `sum(area*max(stage-bed,0))` is conserved. Mass: the source's mass moves to the target (`sum(mass*area)` conserved). Newly unmerged cell: stage of its target, bed of its own bed level; confirm with the water budget. Read `ibm_remap_water_volume` first to confirm its signature and what it conserves.
- [x] **S4. Re-select on every accepted move.** Inside `ibm_update_bank_retreat`, after the sweep check and before the mass budget: run S2 on the candidate clip, then compute the deposit/mass/remap with the post-merge areas. Reject the move (fatal, no partial commit) if a merge target is invalid or disconnected, as init does.
- [x] **S5. Metrics on post-merge topology.** Run `ibm_build_mesh_metrics`, `ibm_set_wet_link_metrics` and `ibm_set_perot_weights` on the post-merge `ln`, exactly as `flow_geominit.f90` does at init. Note the plan limitation (§9.2, ~line 117): rewired links keep their original dx/bed geometry.
- [x] **S6. Guards.** In [unstruc_model.f90:1984–1994](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_data/unstruc_model.f90:1984): remove the `immersed_boundary_merge_area_frac > 0` rejection. Keep serial, STM, no-restart, and no-constituent guards.
- [ ] **S7. Focused gtests** (partly done: (a) via `test_small_cell_merge_bank_toggle` and the shallow-group remap test `test_remap_shallow_group_converges`, 54/54 IBM/MDU ctest; (b) only implicitly covered; (c) rejection without partial commit has no dedicated test yet) in `test_ibm_geometry.f90`: (a) a bank move that makes a cell cross the merge threshold toggles its merge; the water and mass residuals are within tolerance; (b) a source becoming unmerged regains area; (c) a merge target outside the stencil or invalid is rejected without partial commit. Run `ctest -R 'test_ibm|test_mdu'` (previously 47/47 pass) and check no order-dependent failure.
- [ ] **S8. Run the merged moving-bank case c36.** Already generated (`f600_ibm/c36_channel_oblique_ibm_bedload_bank_retreat/`; `ImmersedBoundaryMergeAreaFrac = 0.01`, `ImmersedBoundaryBankErodibility = 0.30`, `ImmersedBoundaryBankCriticalShear = 0.1`, `TStop = 8`; no zero-transport control). Run a scratch copy of its `input/` (git-ignored, e.g. `input_work_c36/`) with `OMP_NUM_THREADS=1 .../dflowfm --autostartstop <mdu>` (about 25 min). Before S6 the run is expected to be rejected at init by the merge guard. After S1–S7: check exit 0, residual logs (`IBM bank budget`), max `mesh2d_ucmag` against the ~2.1 m/s baseline, and re-measure the bank retreat (the §9.3 figures of 23.1 m / 17.1 m were measured with merging off, so they may change).
- [ ] **S9. Documentation.** Done for the case: c36 is generated by `generate_cases.py` (decided 2026‑12‑11) and listed in the family docs. Still to do after S8: update the §9.3 status and the BE-G gates with the measured results.

**Status (checkpoint for resuming; S1–S6 done, S7 open, S8 in progress, S9 open; updated 2026-12-17):**
- **Code state:** S1–S6 are implemented. The earlier 55/55 IBM/MDU result predates the restoration. Rebuilt the Debug CLI and kernel tests; `ctest --test-dir build_dflowfm_debug -R 'test_ibm_geometry\.test_perot_weights_use_geometric_wet_area' --output-on-failure` passed 1/1.
- **Decision (user, 2026-12-16):** use the geometric wet area `A_w` for Perot velocity reconstruction; do not use the raised continuity area `ba_used` to scale the velocity. This preserves the uniform-flow reconstruction and the smooth c05 result. The c36 velocity spikes must be investigated independently; the earlier denominator comparison is not sufficient to establish their root cause. The code and focused test now use `A_w`.
- **Superseded spike diagnosis:** a previous status attributed the c36 spikes to geometric-area weights and described `ba_used` as their fix (max speed 9.2 m/s with geometric area versus 2.09 m/s with `ba_used`). That change made floored-cell velocities too small and is reverted. Treat the two-run comparison as evidence of a trade-off, not proof of root cause; quantify c36 peaks again with the restored denominator and inspect the local cut-cell/merged-link flux reconstruction.
- **Focused regression:** renamed the floor-specific test to `test_perot_weights_use_geometric_wet_area`; it keeps a 0.05 m² wet sliver with a 10 m² floored continuity area and checks that its Perot weight uses 0.05 m².

**Geometric-area reruns, 2026-12-16.** Both local runs (`run_perot_wet_area_20261216.log`,
Debug, one thread) finished 8 h with exit 0. Compare hourly map records, not timestep maxima.

- c05 (merge off): at 3 h the median absolute difference from the mean of positive-speed
  Cartesian face neighbours in cells with stored area 5–20% of full fell from 0.519 to
  0.012 m/s (110 cells). One upstream cell still reaches 3.57 m/s. The previous smooth
  `dflowfmoutput_merge8h` reference has merging **on**; it is not the unmerged control.
- c36 (`input_work_c36`, merge 0.01, `MorStt = BedUpdStt = 3` h): through 3 h the maximum
  absolute speed-field difference from that static merged reference was 1.2e-7 m/s.
  Hourly peak `mesh2d_ucmag` at 3–8 h: 2.09, 8.65, 4.18, 6.57, 7.01, 6.67 m/s.
  Final normal retreat 13.65/8.65 m; logged cumulative residuals −2.54e-6 m³ water and
  +1.38e-5 kg bed. **S8 fails the velocity criterion despite small residuals.**
- At 4 h, 11 of 12 cells above 3 m/s were initially wet slivers that crossed from below
  to above the 1% merge threshold. At 5–8 h, respectively 4/10, 7/7, 14/14 and 12/13
  fast cells crossed since 3 h (including initially dry cells). This is a geometric
  classification, not a recorded merge map. For the 25 m squares the threshold lies in
  the triangular cut regime: compare `h²/(2 |slope| · 625)` to 0.01, with `h` the open
  length on the more exposed vertical side from the hourly bank polyline. Do not infer
  changing area from the static `mesh2d_flowelem_ba`.
- **Replay target for §9.3.2:** one-based face 4048 at (1087.5, 1162.5) m, bank 2.
  Its wet fraction goes from 0.753% to 1.722% between 3 and 4 h. Reconstructing the
  midpoint from logged normal retreat puts the crossing at 11768.94 s (0.989% → 1.025%).
  At 4 h this face reaches 8.65 m/s; the east edge at (1100, 1162.5) already has
  `u1 = −9.12 m/s`, `q1 = −118.20 m³/s`. Thus the anomaly is present on a link, not
  just in plotting the reconstructed velocity. Trace the merge transition and subsequent
  flow solves; the hourly samples cannot establish when the spike started or prove causality.
- **Every-step replay, 2026-12-16 (diagnostic, not causal proof):** ran
  `input_work_c36/c36_bank_transition_detail.mdu` with `Wrimap_every_dt = 1` from
  10800 to 11100 s. At the first logged bank move (10920 s), the budget reports one
  opened cell and two opened links, with a water residual of −3.7e−9 m³. Face 2446
  at (762.5, 987.5) m changes from fill-valued `s1` at 10916.876 s to a valid stage
  at the move; its `mesh2d_ucmag` reaches 3.36 m/s by 10926.667 s. On its recorded
  link 4892, `u1`/`q1` reach −10.96 m/s / −109.22 m³/s by 11062.643 s. At the
  second move (11043.333 s), the log reports zero newly opened cells and links, yet
  face 2446's speed subsequently rises from 7.21 to 10.44 m/s. This associates the
  first acceleration with the first move, but shows that new openings alone do not
  explain the later growth.
- The records exactly at both bank-move times are incomplete whole-domain snapshots:
  only 344 faces have finite `s1`, compared with 2560 in the adjacent records. The
  exact-time row shows face 2446 and its neighbour at 1.19 m while nearby face 2377
  remains near 3.87 m. The 165 time differences between 166 records agree with
  `timestep` within 1.2e-7 s. The first two subsequent steps show `s1` on 2446 at
  1.899 then 5.418 m. South edge 4753 accelerates from 0.294 to 4.967 m/s on the
  first step; east edge 4892 goes from zero to −2.140 m/s. This is not just a
  cell-centre reconstruction spike.
- **Geometry cross-check (one-based map IDs):** integrating the piecewise-linear
  `ibm_bank_y_bnd` lines over each 25 m square identifies exactly one upward crossing
  of 6.25 m² at 10920 s: 2446, from 6.108 to 6.281 m² (0.9773% to 1.0049%).
  It is also the only face gaining valid `s1` between the flanking records. The
  newly exposed geometric cell is **3797**, not 2446. No crossing at 11043.333 s.
  The initial static connectivity puts south edge 4753 between 2377 and 2517,
  consistent with 2446 merged east into 2517 across the narrower opening. The map
  does not directly record changing link owners or merge targets.
- **Why the local stage drops despite a closed budget:** before release, 2517 stores
  238.140 m² (232.031 + 6.108), not the 294.531 m² restored by the 62.5 m² floor
  on 2446. Applying `ibm_unmerge_bank_groups` to the last pre-move sample dilutes
  19788.1 to 15999.4 kg/m². At `CDryB = 1600` this implies a −2.368 m target
  bed change (observed `mor_bl` 2.260 to −0.104 m). Spreading 383.0 m³ over
  294.531 m² gives 1.300 m mean depth; with the observed post-move beds this
  estimates stage 1.197 m versus 1.194 m recorded. This is a scale check, not a
  replay of the intervening flow step, deposition and patch solve. It strongly
  implicates the storage and bed-mass remap in the initial disturbance, but does
  not explain the sustained speed growth. Log the intermediate group states and
  installed link endpoints before changing flux initialisation.
- **Storage-floor transition fix (2026-12-16):** the 1% merge threshold released
  previously merged cells while their geometric wet area was still below
  `baorgfracmin = 10%`; restoring the cut-cell area therefore added artificial
  continuity storage. On re-selection, only cells already merged are now retained
  until their wet area exceeds the maximum of the configured merge threshold,
  relative continuity floor, and absolute `bamin` floor. New merges still use the
  configured merge threshold. The prior merge map must be
  snapshotted before replacing the unmerged-topology snapshot, which otherwise
  deallocates it before selection. This delays release until the area floor no longer
  expands the cell's storage, without changing the configured threshold for new
  merge candidates.
- **Focused checks:** `test_merge_storage_floor` verifies retention below and at the
  relative and absolute area floors, release above the relative floor, and that
  new cells still use the 1% threshold.
  `test_small_cell_merge_bank_toggle` exercises actual mesh installs: storage remains
  continuous across 5%, 10%, and 11% wet-area states.
- **c36 transition replay after the fix:** `input_work_c36/c36_bank_transition_flooraware.mdu`
  completed to 3.5 h with every-step map output from 10800–11100 s. At the 10920 s
  retreat, face 2446 remained merged and dry in output; edge 4892 remained closed.
  Its stage stayed near 3.85–3.90 m, rather than dropping to 1.19 m; the maximum
  cell speed after the move was 2.389 m/s, versus 3.36 m/s by 10926.667 s and
  10.44 m/s at 11062.643 s in the original trace. This validates removal of the
  first spike, not the later 8 h response.
- **8 h c36 validation after the fix:** `input_work_c36/c36_bank_transition_flooraware_8h.mdu`
  completed with exit 0 and hourly maps. The 1–6 h maximum map speeds remain
  2.096, 2.092, 2.092, 2.266, 2.298 and 2.252 m/s; the 7 and 8 h maxima rise to
  3.518 m/s (face 7070) and 3.905 m/s (face 5821), so S8 still fails. Cumulative
  water and bed residuals at 8 h are 5.25e−7 m³ and −5.55e−6 kg; final bank
  midpoint normal retreats are 9.219/6.044 m. Face 7070 is wet by the 7 h map,
  while face 5821 is wet by 8 h. A separate full-run replay wrote 302
  adaptive-step maps in the 23760–24300 s
  window. At the reported bank opening at 24026.68 s, faces 7070 and 5821 were
  still dry/unavailable; neither was involved in that transition. The trace instead
  shows a 5.062 m/s maximum at face 5303 (1662.5, 937.5 m) at 23897.66 s, with
  stage 1.889 m and 103.56 m³/s through its sole incident edge 10413. Its reported
  cell area is 76.96 m² (about 12.3% of a 25 m square), well above the 1% merge
  threshold. This points to a separate bank-adjacent, narrow-link high-speed
  mechanism rather than a merge release. A second 8 h replay wrote 129
  adaptive-step maps around 25080–25320 s. Face 7070 was already active at
  25080 s, with reported flow area 62.80 m² (the 10% floor of a 625 m² cell) and
  76.43 m³/s through its sole incident link. Clipping its cell against the
  time-varying bank polyline gives geometric wet areas 63.34 m² (10.13%) at
  25200 s and 64.01 m² (10.24%) at 25293 s. Its discharge rose to 149.61 m³/s
  and speed peaked at 4.86 m/s; the 3.52 m/s hourly maximum at 25200 s was
  therefore not a one-step release spike. Face 5821 first became valid at
  25242 s, but its edge discharge was still zero then. An 8 h sensitivity run
  with `ImmersedBoundaryMergeAreaFrac = 0.1` completed successfully, but did not
  solve the velocity problem: hourly maxima were 2.065/2.059/2.060 m/s at 1–3 h,
  then 4.372/4.282/3.835/4.532/4.147 m/s at 4–8 h. Final bank retreats grew to
  17.85/12.66 m, versus 9.219/6.044 m at 1%; residuals were −2.57e−6 m³ water
  and −5.80e−5 kg bed. Do not adopt the 10% threshold; investigate the
  bank-adjacent active-link flux and velocity reconstruction instead.
- **10% run, 4 h hotspot diagnosis (2026-12-17).** The 4.37 m/s maximum is
  at face 4239 (1462.5, 837.5). It has two causes, which act together:
  1. *Bank-toe deposit shoal.* Each accepted move deposits
     `sweep × bank_height (3 m) × (1−p) × ρs` uniformly over the cut cell and
     its wet one-ring ([m_ibm_bank_erosion.f90](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/m_ibm_bank_erosion.f90:277)).
     By the 4 h map (14400 s), the bed of face 4239 had risen from −0.16
     to 2.99 m, so its depth fell from 3.99 to 0.76 m. The moves just
     before that snapshot were at 14082, 14203 and 14323 s (sweeps 501,
     690 and 938 m²). The 1602 m² move at 14443 s came after the snapshot
     and does not explain the 4 h state. Its two open faces still carried a 45.5 m³/s inflow. The bed is
     flat (−0.16 m) in the bathymetry, so the whole rise is deposit. The
     1% run shows the same 3–3.9 m deposits (for example face 341 at 5 h,
     where h = 0.76 m).
  2. *Merged-sliver link.* Face 4328 (3 m², 0.5% wet) is merged into 4239.
     Link 8474 between them is closed. The group drains through the
     sliver's external link 8650 (wet length 3.4 m, au ≈ 2.6 m²) at
     q = 41.2 m³/s and u1 = 15.85 m/s. That flow runs from s1 = 3.752 m
     into s1 = 3.812 m, so it is against the surface gradient. The rewired
     link enters the target's Perot sum, which gives |u_c| = 4.37 m/s. The
     geometric Perot over the target's own faces gives only 0.88 m/s. The
     link opened at the 14323 s move (zeroed) and reached this speed within
     about 80 s. Suspects are momentum advection or the friction depth on
     rewired slave links into small volumes, not the pressure gradient.
  Next: trace u1 and its momentum terms on link 8650 between 14323 and
  14400 s. Separately, reconsider where the toe deposit goes. A deposit of
  roughly bank height over a one-ring footprint shoals the channel by up to 3 m.

- **1% run, 7 h high-resolution trace (2026-12-17).** The every-step map in
  `input_work_c36/dflowfmoutput_spiketrace_7h/c36_bank_transition_7h_map.nc`
  covers 25080–25320 s. Face 7070 (1987.5, 1112.5) reaches 4.86 m/s at
  25293 s, while its link 13930 reaches 5.87 m/s at 149.6 m³/s. Thus this is
  a real link-speed increase, not only a Perot cell-centre reconstruction
  artifact. Over 25255–25305 s, link speed varies from 4.05 to 6.05 m/s and
  discharge from 115 to 173 m³/s; face stage oscillates between 2.16 and
  5.26 m while the adaptive timestep is 1.16–3.21 s. Between 25290 and
  25293 s, the stage ordering across link 13930 reverses, but its discharge
  retains its sign. The 25242 s bank move opened zero cells and links, so
  this is not an immediate newly-opened-link spike.
  Intersecting the bank-line segment with the cell bounds gives about
  64 m² wet area for face 7070 at the spike (10.2% of the 625 m² cell).
  At 8 h, face 5821 has about 66 m² (10.6%) and link 11620 has
  `q = −135.2 m³/s`, `u1 = −4.88 m/s`; only hourly output is available there,
  so its temporal behavior is unconfirmed. Both estimated areas exceed the
  configured 1% merge threshold and are just above the 10% sensitivity
  threshold, so neither threshold merges these cells. The
  static `mesh2d_flowelem_ba` field is not the current bank-clipped area and
  must not be used for these estimates. This points to an oscillatory
  near-minimum-area bank-cell/link flow response rather than merge-release
  hysteresis alone. The first 1 s `DtMax` attempt used the stale installed
  executable, warned that the bank-erosion options were unknown, and produced
  no IBM bank fields; its output is retained under the explicitly invalid
  `*_invalid_noIBM` names and is not evidence.
- **1 s timestep sensitivity (valid run).** The rerun with
  `build_dflowfm_debug/dflowfm_cli_exe/dflowfm`, unchanged 1% merge threshold,
  and `DtMax = 1 s` completed successfully. At face 7070 over 25255–25305 s,
  stage stayed within 3.725–3.743 m, link 13930 within 1.25–1.36 m/s and
  40–44 m³/s, and cell-centre speed peaked at 0.99 m/s. In the original trace,
  these ranges were 2.16–5.26 m, 4.05–6.05 m/s and 115–173 m³/s, with a
  4.86 m/s cell-centre peak. The maximum cell-centre speed anywhere in the
  same interval of the 1 s run was 2.05 m/s (face 423).
  This is strong timestep sensitivity, but not a fixed-geometry convergence
  test: at 25293 s the bank-line midpoint was about 1.55 m farther retreated
  in the 1 s run, and the clipped wet area of face 7070 was about 81 m²
  instead of 64 m². Do not treat the lower velocity as a fix or change the
  merge threshold based on this alone. Next isolate the local hydrodynamic
  response at the same prescribed bank geometry, then compare the CFL/time
  integration and aperture-depth terms before choosing between a solver
  stability change and virtual/group storage treatment.

- **Fixed-bank timestep replays (2026-12-17).** All three local runs reproduce
  the original stage, link flux and velocity, cell velocity, bank vertices and
  `mor_bl` exactly at all 103 map times through 25260 s. At that time the
  debugger freezes bank and bed updates in memory, then changes only the
  timestep controls. The seed has a 64.008 m² storage area at face 7070,
  stage 3.687 m and centre speed 3.688 m/s; thus the runs start with a
  pre-existing hotspot. Bank vertices and `mor_bl` are identical to the seed
  at every mapped step thereafter. All exit successfully. No solver changes.
  The every-step maps cover 25080-25320 s; the runtime traces continue to
  25380 s. Results below exclude the common seed and end at 25320 s.

  | `DtMax` / `CFLMax` | Accepted steps (range, s) | Face 7070 stage range (m) | Link 13930 speed range (m/s) | Link 13930 discharge range (m³/s) | Face 7070 centre speed peak / final (m/s) |
  |---|---:|---:|---:|---:|---:|
  | 60 s / 0.70 | 26 (1.16-3.21) | 2.161-5.261 | 4.05-6.05 | 115.2-173.5 | 4.86 / 3.69 |
  | 60 s / 0.35 | 38 (0.83-1.67) | 3.613-4.168 | 2.68-4.24 | 77.0-121.1 | 3.73 / 2.45 |
  | 1 s / 0.70 | 60 (1.00) | 3.458-4.352 | 2.14-4.28 | 61.1-121.7 | 3.75 / 1.88 |

  With the original settings the spike recurs at the same time and magnitude
  as in the unfrozen run, and another stage excursion occurs after 25320 s.
  Both shorter-step trials damp it, more strongly with the 1 s cap. The
  original timestep estimator uses outflow only
  ([setdtorg.f90:135](../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute/setdtorg.f90#L135)).
  At face 7070, `dt*Qout/V` stays below 0.70 while `dt*Qin/V` reaches 2.39
  using the prior solved fluxes at timestep selection. That explains why the
  outflow CFL alone does not demand smaller steps here, but it does not explain
  the local continuity error below.

- **Late spike diagnosis: stale sparse pressure connectivity.** The first
  post-freeze adaptive step changes the storage of face 7070 by -8.19 m³
  despite a net solved inflow of +93.04 m³/s over 2.727 s. The local
  residual `ΔV/dt - (Qin - Qout)` is -96.04 m³/s. The recorded outflow
  matches link 14099 to within 4e-6 m³/s in every replay; link 13930's
  theta-weighted flux identity holds within 2e-8 m³/s. The discrepancy is
  therefore between the stage solve and the discharged flux, not a velocity
  reconstruction error. The small logged bank-remap residuals do not test
  flow-solve continuity.

  At initialization a debugger probe shows link 14099 connects 6984 to
  7154, with `Lv2(14099) = 28258` pointing to the (7154, 6984) matrix entry.
  After unmerging, face 7070 drains through that link to 7154.
  [The bank update](../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/m_ibm_bank_erosion.f90#L370)
  installs the changed `ln` and `nd`, but the
  [sparse mapping](../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_utils/solve_guus.F90#L427)
  is built at [flow initialization](../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/prepost/flow_flowinit.f90#L400)
  and is not rebuilt on retreat.
  [Stage assembly](../src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute/s1ini.f90#L334)
  uses the new endpoints for the diagonal and right-hand side, but the old
  `Lv2` slot for the off-diagonal. In row 7070 the missing term predicts a
  residual of `-theta*au*fu*s1(7154)`. Approximating `fu` without damping
  as `theta*g*dt/d_wet`, with the independently clipped wet-centroid
  distance `d_wet = 15.733 m`, predicts -96.32 m³/s on the first adaptive
  step and matches the measured residual within 0.4% over all three mapped
  traces. The 1 s cap still leaves -35.13 m³/s on its first step: smaller
  steps reduce the error but do not repair the missing pressure connection.

  **Fix and full-run validation (2026-12-17).** The bank-mesh installer now
  reports whether any `ln` endpoint changed. After a committed bank move with
  changed endpoints, the bank routine calls `reducept(ndx, lnx)` to rebuild
  the sparse pressure matrix and link-to-entry map before the next flow solve.
  Aperture-only moves do not rebuild. The merge-toggle gtest checks that
  retaining a merge and changing geometry without a toggle leave topology
  unchanged, while merge release and reapplication report a change.

  The full c36 run with original settings (`CFLMax = 0.7`, `DtMax = 60 s`,
  1% merge, `MorStt = BedUpdStt = 3 h`) completed 8 h in
  `input_work_c36/matrix_refresh_8h/` with exit 0 and no fatal errors. The
  sparse matrix was reinitialized 147 times for 147 bank moves with endpoint
  changes (148 `nogauss, nocg` records including initial setup). The late
  spikes were removed: hourly global maximum cell-centre speeds at 1–8 h are
  2.096, 2.092, 2.092, 2.262, 2.052, 2.196, 1.987 and 2.070 m/s. At 7 h,
  the maximum fell from 3.518 m/s at face 7070 to 1.987 m/s; at 8 h, from
  3.905 m/s at face 5821 to 2.070 m/s. The remaining peaks at 4 h (face
  267, 2.262 m/s) and 6 h (face 341, 2.196 m/s) are separate from the late
  hotspot and leave S8's roughly 2.1 m/s criterion unresolved pending a
  documented acceptance margin. Final midpoint normal retreats are 10.463 m
  and 8.242 m. The final logged total water and bed residuals are
  `−7.27e−8 m³` and `−1.87e−5 kg`.

  This supports the sparse-connectivity diagnosis: changing the pressure
  matrix pairing removes the late-time velocity spike without reducing the
  timestep. It does not yet verify the local per-step continuity residual
  independently, nor close S8. Keep the 1% threshold and geometric Perot
  weights. Next investigate the distinct 4 h/6 h peaks, assess S8's velocity
  margin, then run the fixed-bank c05 and IBM-off controls before treating
  this as complete.

  Local outputs: `input_work_c36/fixed_bank_{adaptive,cfl035,dt1}/`, each
  with `replay.log` and `dflowfmoutput/c36_fixed_bank_replay_map.nc`; full
  run output is `input_work_c36/matrix_refresh_8h/dflowfmoutput/`.

**Historical experiment only: raised denominator, morphology from t = 0 (superseded).**

- **8 h c36** (`input_work_c36/run_c36_perot_fix.log`): exit 0, 0 FATAL, last retreat record at t = 28690 s, final map at 28800 s. Max `mesh2d_ucmag` is 2.45 m/s (at 3 h); p99 is about 1.55–1.60 m/s throughout; no cell exceeds 3 m/s. This exceeded the ~2.1 m/s baseline by 0.35 m/s (about 17 %).
- **Budgets:** water residual is about 3.5e-6 m³ (tolerance check to do); bed residual is about 2e-5 kg against about 5.2e8 kg substrate. `bedload in` is the time-integrated net inflow through the open boundaries (`bank_bedload_flux`, [m_ibm_bank_erosion.f90](/workspaces/Delft3D_2/src/engines_gpl/dflowfm/packages/dflowfm_kernel/src/dflowfm_kernel/compute_sediment/m_ibm_bank_erosion.f90:173)). It goes from about +5e3 kg early to −3.7e5 kg at 8 h, so it is net bedload **leaving** downstream. The budget still closes with it, so the sign convention is consistent. This is not yet checked against an independent physical argument.
- **Bank retreat changed a lot with the fix.** Same merge-on run, final midpoint normal retreat: geometric denominator 27.6 m (bank 1) and 15.9 m (bank 2); fixed denominator 15.4 m and 3.9 m. The merging-off baseline in §9.3 (23.1 / 17.1 m) predates the fix, so it is **not** a like-for-like reference. Merging-off control with the fixed code (`/tmp/c36_off8h`, `EXIT=0`, 0 FATAL, final map 28800 s): final normal retreat 18.1 m (bank 1) and 12.7 m (bank 2), versus 15.4 m and 3.9 m with merging on. Max `mesh2d_ucmag` is 2.01 m/s over the whole run, p99 about 1.60 m/s, p90 about 1.27 m/s. So the Perot fix alone meets the ~2.1 m/s acceptance, and the 2.45 m/s overshoot in the merge-on run is caused by merging. Merging also changes bank 2 retreat by about 9 m, which is not yet explained and must be checked before S8 is accepted.
- **Still open:** S7(c) (rejection without partial commit has no test); the dry-cell next-step behaviour (decision a) was not inspected; the IBM-off bit-identical regression (33/33 f600 via `build_regression/compare.py`) has not been run; S9 (§9.3 and BE-G gates) waits on the decisions above; scratch cleanup of `/tmp/c36_exp_*` and `/tmp/c36_off8h` is pending.

### 9.3.2 Delft3D 4 PLIC/VOF bank erosion: lessons for FM (2026-12-16)

Source review of `research/Deltares/20170728_PLIC_VOF_bankEROSION` at
[`b61f75e9e78c`](https://github.com/Deltares/Delft3D/tree/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src).
This is a structured-grid ADI research implementation, not a validated FM reference run.
The distinction that matters for c36 is between **changing the geometry**, **initialising fluxes
on that geometry**, and **estimating the stress that drives the next move**. The branch treats
these separately; none requires damping the physical cell-centre velocity by the storage floor.

**Trace of a morphodynamic step.** Line numbers refer to the pinned revision, not the current tree.

1. [trisol.f90, first stage](https://github.com/Deltares/Delft3D/blob/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/main/trisol.f90#L2457)
   and [second stage](https://github.com/Deltares/Delft3D/blob/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/main/trisol.f90#L3766)
   call `bott3d` before `UPDATEbank` (`cutcell == 2`, `nst >= itmorB`, half-step `hdt`).
   [bott3d.f90](https://github.com/Deltares/Delft3D/blob/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/compute_sediment/bott3d.f90#L1094)
   integrates unit bedload transport over open widths (`guu*aguu`, `gvv*agvv`), optionally
   averages bed-mass increments over virtual groups (1311–1316), then reconciles low/high bed
   depths (1574–1602). Bank erosion receives the **full** cell area, not the reduced bed-update area.
2. [COMPUTEtau.f90](https://github.com/Deltares/Delft3D/blob/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/compute_banks/COMPUTEtau.f90#L368)
   constructs depth-mean velocities, projects onto the interface or edge tangent, and uses
   `tau = 9810 U_parallel²/C²` in the Chezy path. It explicitly notes alternating erosion of
   small and large interface cells. Velocity, shear and erosion-rate smoothing are separate
   options, not interchangeable: squaring and thresholding are nonlinear. `SUBRsmoothEb.f90:115–173`
   excludes one-exit neighbours in its stencil. [UPDATEbank.f90](https://github.com/Deltares/Delft3D/blob/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/compute_banks/UPDATEbank.f90#L451)
   handles internal segments and grid-aligned edges separately. The ordinary moving-interface
   law above threshold is `Eb = MF Kbank (tau/taucr − 1)`; displacement is `Eb*dt`.
   FM uses dimensional excess stress and a mass-to-speed conversion. Do not copy `Kbank` numerically.
3. `UPDATEbank:531–713,757–821` sweeps segments along normals, checks stencil reach, takes the
   **union** of neighbouring erosion polygons and intersects it with each cell's old bank portion.
   Overlaps therefore count once. `poros` is open plan area fraction, **not sediment porosity**:
   add `A_eroded/A_full`. Bulk volume is `A_eroded*(dpLnew−dpH)` (depth positive down).
   Newly exposed cells use old open neighbours for low-bed depth, stage and concentration.
   [reconVOF.f90](https://github.com/Deltares/Delft3D/blob/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/compute_banks/reconVOF.f90#L454)
   includes a Parker–Youngs normal estimate and an `ALPHAvof` intercept from the fraction (814).
   For future multi-segment FM banks, test overlapping sweeps, a grid-aligned bank and a corner
   crossing against the old/new polygon difference before considering a change of representation.
4. **Not all distribution modes conserve sediment.** `TYPEdistrBANKerod` starts at 1
   (`flow2d3d_data/src/gdp/initimbound.f90:496`, overridable in `rdimbound.f90:889`).
   `UPDATEbank:842–1035` mode 1 does not return the eroded volume; mode 2 deposits it uniformly
   over open area in a 3×3 stencil; mode 3 partitions between bed, suspended source and wash loss.
   Mode 3 computes a stage correction then sets `ds1=0` (989–990); the source warns about tracer
   conservation. Keep FM's connected-patch water solve and explicit solid-mass budget. For a future
   split, check deposited + suspended + exported dry mass against the swept solid inventory per
   fraction, keeping exposed substrate separate. Do not spread across a disconnected bank.
5. `trisol:2504–2602,3807–3895` refreshes volumes, geometry, face depths and fresh links.
   [PLIC_VOF_STEP](https://github.com/Deltares/Delft3D/blob/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/compute_banks/PLIC_VOFdelftSUBR.F90#L199)
   checks wetness, reconstructs the interface and revisits optional virtual merges. `virtMERG.f90:119–137`
   assigns an area-weighted group mean, not FM's link rewiring. `UPDATEbank:1122–1123` warns that
   old apertures cannot identify a merge partner for a newly opened cell. There are multiple merge
   passes, including `UPDATEbankdaCANC` after fresh-link handling; do not transplant their order blindly.

**Experiments for c36, in priority order (proposals, not solver changes).**

1. **Separate link velocity from reconstructed velocity.** At the first anomalous move log old,
   clipped and finally installed widths, endpoints/merge owner, depth, `q1`, `u1`, wet area and
   each face contribution to `uc` before and after the move and after the next flow solve. Classify
   retained, reopened, closed and rewired links separately. Check `Q = u h w` on the final geometry.
   [FRESHqx.f90:80–99](https://github.com/Deltares/Delft3D/blob/b61f75e9e78c5771e8ddef878a1281321bd4e89d/src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/compute_banks/FRESHqx.f90#L80)
   sets new discharge to zero but scales retained discharge by `w_new/w_old` in the active ADI
   direction (constant discharge per width). `fullyBANKtoFRESH.f90:77–105` separately seeds fresh
   velocity from previously open neighbours for `Irov=0`. FM currently holds retained discharge
   fixed and divides velocity by the width ratio **before** installing merges
   (`m_ibm_bank_erosion.f90:350–392`). Pure widening lowers that velocity; look for narrowing or
   changed connectivity before blaming this operation. Compare the two rules on an identical
   prescribed move, checking patch continuity and momentum as well as peak speed. Never divide
   by a closed aperture or average an empty neighbour set.
2. **If link speeds are bounded but `uc` spikes**, check whether the installed external faces,
   midpoints, centroid and area describe the same merged region. Replay a uniform tangential field
   across a merge/unmerge and check the M3 identity with internal faces removed. Repeat with a
   fixed bank, prescribed retreat and merging off to separate geometry errors from shear feedback.
3. **If only the erosion driver oscillates**, compare FM's weighted bed-shear proxy with
   bank-tangential stress sampled on connected wet neighbours. Record the unsmoothed signal,
   one-exit cells and both banks' retreat; test smoothing only in the driver, not the flow field.
   For all trials retain the c05 smoothness check, c36 pre-motion baseline, S8 velocity checks
   and §9.2.5 water/solid budgets. The historical branch does not establish the cause of FM spikes.

---

## 10. Suggested implementation order and review checkpoints

The following is the historical flow-only POC order. For the proposed subsequent
morphodynamics work, use §9.3 for the first implementation slice and §9.2.4 for the
broader programme and its distinct approval gates.

1. **W0 spike** → **Checkpoint A**: assumptions note, decisions D1–D5 confirmed.
2. **W1 + W2** (config + Cartesian check + U1–U8, U23, U24) → **Checkpoint B**: design review of
   the module API and messages. No behaviour change when off.
3. **W3** (geometry + U9–U16 + cross‑check) → **Checkpoint C**: geometry fields inspected on the
   oblique mesh (plots in the PR).
4. **W4 + W4b** (M3 reconstruction; M1 step 1 + M2) with U25–U29 → **Checkpoint C2**:
   - review of the momentum hooks;
   - W0's M1 error measurement compared before and after, on the I3/I9 set‑ups;
   - confirmation that IBM off is bit‑identical and the hook overhead is < 1 %.

   *Status 2026‑10‑31:* code in place; Checkpoint C2 not passed — the review found F1–F14
   (§1.1), and no IBM case runs yet.
4b. **W3b** (integrated cut‑cell robustness: node snapping, open‑boundary links, multiple
   polygons, classification tolerance, MPI wet bed, independent area check, vertex limit) with
   U31–U36, plus the W1/W2 fixes F4–F6 and the generator fixes of §7.2 items 4–5 →
   **Checkpoint C3**:
   - c05, c06, c09 and c14 initialise with IBM on; c06 passes the two-rank 0.05-hour smoke run.
     Annulus IBM c24 and c27 also initialize, but `verify_metrics.py --geometry` is not yet
     present; U31–U35 pass their focused regressions, including U32's synthetic virtual-boundary
     link, but U36 remains, so C3 is still open;
   - D9 and D10 decided; IBM union clipping is implemented, while the legacy non-IBM
     multi-polygon path remains unchanged;
   - annulus input pointers have been updated locally; do not `dvc push` until the remaining
     validation and reference/TestBench work is complete.
5. **W5 + W6** (diagnostics, cases I1–I5, I7, I8, I9) → **Checkpoint D = first merge
   (smallest useful vertical slice)**:
   - opt‑in IBM on Cartesian meshes;
   - cut‑cell continuity (existing);
   - consistent normal pressure gradient, wet bed levels and wall‑consistent reconstruction;
   - diagnostics and map fields;
   - unit tests plus 9 TestBench cases (with variants);
   - stage 0 and stage 1 criteria met.
6. **W7** (M1 step 2 stability study) → **Checkpoint E: strategy decision**:
   - (a) stable ⇒ continue Strategy 2;
   - (b) unstable ⇒ choose between D8 (matrix extension, W10) and Strategy 3 (dedicated
     Cartesian solver via `select case (flow_solver)` in `flow_run_single_timestep.f90:70`),
     based on the measured I7/I9 errors with step 1 only.
7. **W8 + W8b** (M4, ghost fill, refinement) → **Checkpoint F**: stage 2.
8. **W9** documentation, alongside each merge.
9. Later: W10–W14, each with its own plan and review.

---

## 11. Commands and evidence needed to validate the completed work

Commands come from `.github/skills/*/SKILL.md` and `doc/unit-testing.md`. On Linux the build
directory is `build_<config>_<build-type>`, per the build‑delft3d skill.

```bash
# Format changed Fortran (repo root; uses .fprettify.rc)
tools/fprettify/run_fprettify.sh src/engines_gpl/dflowfm/packages/dflowfm_kernel

# Build FM (Debug for development; Release/RelWithDebInfo for TestBench timing)
python build.py --config dflowfm --build-type Debug --build --keep-build
# If the fm-suite build is used and stops in the unrelated preC-SUMO test target (F14),
# build only the D-Flow FM executables:
cmake --build build_fm-suite_debug --target dflowfm-cli dflowfm_dll dimr --parallel

# Direct smoke run of one case without TestBench (copy the input; never run in input/)
cp -a <case>/input <case>/input_work && cd <case>/input_work
OMP_NUM_THREADS=1 <build>/dflowfm_cli_exe/dflowfm --autostartstop <case>.mdu

# Unit tests (f90tw/gtest names are <suite>.<test>)
ctest --test-dir build_dflowfm_debug --tests-regex 'test_ibm|test_mdu_file_read_write|test_unstruc_model' --output-on-failure
ctest --test-dir build_dflowfm_debug --output-on-failure        # full unit suite, stage 0

# TestBench (from test/deltares_testbench, inside its venv)
cd test/deltares_testbench
python TestBench.py --compare --config configs/dimr/dimr_dflowfm_lnx64.xml \
    --filter testcase=<I1,I1b,I2,I3,I4,I7,I8,I9 names (with variants)>
python TestBench.py --compare --config configs/dimr/dimr_dflowfm_lnx64_parallel.xml \
    --filter testcase=<I5 name>
# Stage 0 regression: run the full dflowfm configs (or TeamCity), compare against main.

# Analytical acceptance (per case, after a run)
python data/cases/e02_dflowfm/f600_ibm/doc/verify_metrics.py <case> <work_dir>/dflowfmoutput
```

**Evidence to attach to the first‑merge PR**:

- Resolution of every finding F1–F14 of §1.1 (fix, test ID, or accepted limitation).
- `verify_metrics.py --geometry` output for all IBM and cut‑cell cases (stage 1 geometry row).
- W0 assumptions note (A1–A11), including the measured M1 error before the fix.
- Unit test log (all `test_ibm_*` passing).
- `.dia` excerpts for I4: Cartesian check result, `ncut`, `nghost`, `nfloored`, `min_area_frac`,
  `area_deficit`, cross‑check OK, IBM timer.
- Metric table for I1/I2/I3/I4, I7, I8 and I9 (§7.2) against the §8 stage 1 targets, plus
  calibration values from I1 and the aligned I9 basin. The table includes `R_mom`, `E_grad` and
  the I9 spurious velocities.
- Plots: plan view of h and |u| for I2, I3 and I4 (like paper Fig. 4); centreline h and |u| (like
  Fig. 5); near‑bank tangential velocity profile; I9 velocity magnitude maps for staircase / I3 /
  IBM (spurious‑current pattern along the banks); I7 ζ(r) and v_θ(r) against Eqs. 23–24.
- Δt statistics (I4 vs I1/I2) and % steps limited by cut cells.
- MPI comparison I5 vs I4.
- Proof of no regression with IBM off (TestBench run or TeamCity build link).
- Rejection messages for U3/U4/U6 and the config errors.

## 12. Self-check against the planning prompt

Checked against the planning prompt (v2, now merged here and removed). `[x]` = satisfied by this
plan; `[ ]` = open, with the reason.

- [ ] Every existing feature in §2.1 of the prompt is reused, extended, replaced, or bypassed, with a reason. Open: the §2.2 table lists the features, but the reason is not stated on every row.
- [ ] Every degenerate case in §3.2 has a named test. Open: check each row of the §3.2 table (plan ~line 594) against §7.
- [ ] Every new keyword is implemented or rejected with a tested message. Partly: the rejection rules are in §5.5 and §5.7. Their tests are still targets.
- [ ] Every option interaction is supported, rejected, or ignored, with a test (§5.7). Most rows have a status, but many tests are still targets.
- [ ] IBM-off results are proven bit-identical, and the hot-loop overhead is measured. Done: 33/33 f600 cases bit-identical to the pre-IBM baseline (§0). Open: MPI IBM-off run (c06 was run serially) and the hot-loop timing run (F11).
- [x] Verification uses an oracle independent of the code under test (analytical solutions, §8 and §7.2).
- [x] Every work package has a definition of done that requires executed, passing tests (§6, §8). Status is tracked per work package in §0.
- [ ] Every build and test command names the exact target and has been checked against the repo docs. Open: §11 names targets; the check against the repo docs has not been done.
- [ ] Every path, symbol, and line reference was checked in the repository. Open: references in §1.1 and §2.2 were verified at the review date (2026‑10‑31); re-check before implementation.

