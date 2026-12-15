# Handoff: palmisland NaN regression (resume here)

Written 2026-12-14. Read this first, then `palmisland-current-findings.md` (findings, decision tree, cleanup checklist) and `plan.md` (bisect table).

## Goal

`e01_f10_c25-palmisland_4dom` (Delft3D 4, TestBench) passes on `main` (`5b421ddca4`) but gives NaN after one timestep on `all/feature/DELFT3D-37854_common_trachytopes` (HEAD `66363b00c4`). Find the root cause, apply a surgical fix, verify, then clean up. Do not commit or push without asking the user.

## Where things stand

- Root cause: NOT found yet.
- Fix: NOT applied. HEAD source has only temporary DBG probes (see below).
- Known so far:
  - Layer 2 of `cfurou` (`tru` domain) is NaN before the `lftrto` block. `lftrto = F` in all four domains, so the HEAD-only `trtrou` block is NOT the writer.
  - NaN enters between `rdhyb` (layer 2 clean in all domains) and `PRE_TAUBOT`. `taubot` propagates it, it does not create it.
  - NaN cells cluster on row `m=172` in `tru`.
- Separate sediment-only bug (not fixed, ask the user before fixing): `dwnvel.f90` never assigns `h1` (~line 132).

## Current build and probe state (IMPORTANT)

- The last HEAD Debug rebuild was interrupted. `/tmp/build_bisect2.log` is empty. No build process is running. The install is stale relative to the newest probes.
- Newest probes were added to `src/engines_gpl/flow2d3d/packages/flow2d3d_manager/src/tricom_init.F90`: `DBGB PRE_INCHKI`, `PRE_CALDPS`, `PRE_CALDPU`, `PRE_SETWAV`, `PRE_INCHKR`. Each prints the layer-2 NaN count using `gdp%gdr_i_ch%cfurou` as the pool offset. An earlier attempt with bare `cfurou` failed to compile (error #6404), so the fix is in place.
- Engines symlink `test/deltares_testbench/data/engines/teamcity_artifacts/lnx64` points at `/workspaces/Delft3D_3/build_d3d4-suite_debug/install`.

## Modified files (all temporary DBG probes; revert before any fix)

- `src/engines_gpl/flow2d3d/packages/flow2d3d_io/src/input/rdhyb.f90`
- `src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/inichk/inchki.f90`
- `src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/inichk/inchkr.f90` (DBG, DBGC, DBGL)
- `src/engines_gpl/flow2d3d/packages/flow2d3d_kernel/src/main/trisol.f90`
- `src/engines_gpl/flow2d3d/packages/flow2d3d_manager/src/tricom_init.F90` (POST_CALDPS, DBGB)

Also: worktree `/tmp/d3d_main` (detached at `5b421ddca4`, `DBGM` probe in `inchkr.f90`, Debug install there).

## Next steps (in order)

1. Rebuild HEAD Debug: `python build.py --config d3d4-suite --build-type Debug --build --keep-build > /tmp/build_bisect3.log 2>&1; echo EXIT=$?`. Run it async and wait for the result. Check for `EXIT=0` and no `error #`.
2. Run TestBench palmisland (from `test/deltares_testbench`): `.venv/bin/python TestBench.py --compare --config configs/delft3d4/delft3d_lnx64_hp_flow.xml --filter testcase=e01_f10_c25-palmisland_4dom`.
3. Read the `DBGB` lines per domain: `grep -a -h "DBGB" test/deltares_testbench/data/cases/e01_d3dflow/f10_dd/c25-palmisland_4dom/input_work/tri-diag.tru`. Find the first call that makes `L2nan` non-zero. Check for stale blocks (the file is appended).
4. Trace the writer into that routine. Candidates: `chkkc`, `caldps`, `caldpu`, `inchki` internals, and `rdtrt` / `readmd` setup of `lftrto`.
5. Find why main has no NaN with identical code (diff the candidate routine against main).
6. Make a surgical fix. Rebuild. Verify palmisland has no NaN and `e01_f06` still passes.
7. Revert probes with `git checkout --` on each file listed above. Confirm `git status` shows only intended changes.
8. Clean up (checklist in `palmisland-current-findings.md`): worktree `/tmp/d3d_main`, engines symlink, generated `input_work` outputs, Conan profiles, `/tmp` scratch. Leave the pre-existing untracked `.dvc/` and `egg-info` alone.
9. Update `plan.md`. Report the `dwnvel.f90` bug and ask whether to fix it.

## Findings from the watchpoint and stack session (added)

- `dwnvel` `h1` is already assigned at HEAD (`dwnvel.f90:134`), so that item is closed.
- `trtrou` is not involved: `lftrto = F`, so the `if (lftrto)` block in `inchkr.f90` never runs.
- NaN is first written to `cfurou` layer 2 of `tru` inside `inchkr` (after `PRE_INCHKR`). The writer is an I/O runtime store of `lundia` (-133) into the pool. The first hit was in my DBGQ `write(lundia,...)` line, so the probe may trigger the store. HEAD has no such write.
- At `inchkr` entry in `tru` (gdb, `/tmp/gdb_sp.log`): `sp` lies inside the `cfurou` pool block. `blk = sp - 0x1F68D0`, and element 257250 is 448 bytes below `sp`. Deeper calls from `inchkr` therefore write into that element.
- The pool is a plain `malloc` (`src/utils_lgpl/esmfsm/packages/esmfsm_c/src/esm/local.cpp:179`). The `/proc/<pid>/maps` at entry (`/tmp/gdb_map.log`) shows that `sp` and `blk` lie inside one merged 17 MB `rw-p` region. Its top guard is at `0xde33f1f9000`, and it has no guard between the pool and the stack. This looks like a 2 MB DD pthread stack merged with the pool block. The stack bounds are inferred from the maps; gdb inferior calls failed (`Couldn't write registers`).
- Working hypothesis: the `cfurou` pool is freed or reused while the tru domain still uses it, or the stack and pool overlap. The allocation path that causes the overlap is not yet identified. Next: trace who frees or reallocates the tru pool, and check HEAD without probes.

## Clean HEAD results (added, probes reverted)

- All DBG probes were reverted with `git checkout --`. The probe diff (590 lines) is saved at `/home/dev/.copilot/session-state/e19d72cb-69e5-43ad-83d2-57e187b537be/files/dbg_probes.patch`. The Debug build was rebuilt from clean HEAD (`/tmp/build_clean.log`, EXIT=0).
- Palmisland NaN reproduces on clean HEAD: `tri-diag.tru` reports `ERROR NaN found after 1 timestep(s)`, then `Flow exited abnormally`. The NaN is real and not a probe artifact. The process then aborts with an uncaught `char const*` exception (exit 134). The abort path is pre-existing.
- `e01_f20_c17-101` passes on clean HEAD (TestBench `OK`, zero diff, `/tmp/tb_c17101_clean.log`). The earlier SIGSEGV was caused by the DBGC NaN-check probe in `inchkr.f90` (about line 1440), which read past `offs(k)+ii`. It was not a trachytopes bug.
- The other failing testcases from the TeamCity list all pass on clean HEAD (TestBench `OK`, every row, logs `/tmp/tb_e01_f20_c*.log`): `e01_f20_c18-102`, `c19-103`, `c20-104`, `c21-105`, `c22-106`. None need a fix on this branch. The palmisland NaN is the only remaining failure from this investigation.
- After merging `main` (`9236dec878`, Release build, `build_d3d4-suite_release`), the six `e01_f20_c17-101`..`c22-106` cases still pass. Palmisland still fails with `ERROR NaN found after 1 timestep(s)` (24 of 24 rows ERROR).
- Still open: the stack/pool overlap was observed only in the probed build. Verify it on clean HEAD before treating it as the cause.

## Open items

- Is the palmisland TestBench ERROR at `trim-tru.dat` `coordinates()` a second issue? Unknown.
- `367a1bc95f` is unclassified (needs system gdal/proj/PETSc).
- Debug vs Release in CI is unknown (CI logs unavailable).
- Row `m=172` clustering: check for a pool overlap or subdomain edge.

## Commands and environment notes

- Build: about 3-5 min incremental. Watch for stale CMake cache (`*_FOUND:INTERNAL=` empty): fix with `cmake -U GDAL_FOUND build_d3d4-suite_debug`.
- Symlink must point at the install under test (`rm -f` then `ln -s`).
- Conan profile names differ by commit: `delft3d_alma8_intel_2024` (at `367a`), `_v3` (at `65be`/`ddfc`).
- Probe output goes to `tri-diag.<dom>` in `input_work`, not to `/tmp`.
