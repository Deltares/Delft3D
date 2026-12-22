# Delft3D build tools

Python tools that are used while building Delft3D, or that developers run manually.
They share one `pyproject.toml` and one `uv.lock` in the repository root, so third-party dependencies are declared in a single place
and `uv run <tool>` works from any directory in the repository. The package sources are in `tools/build-tools/src`.

Scripts that belong to one specific library, are used only by TeamCity (see `ci/python`), or are used only by the TestBench
(see `test/deltares_testbench`) do not live here.

## Contents

| Package / module | Entry point | Purpose |
|---|---|---|
| `deltares_build_tools.fortran_styler` | `fortran-styler` | Fortran style checker/converter. See its [README](src/deltares_build_tools/fortran_styler/README.md). Run during the build via `src/cmake/compiler_options/fortran_styler.cmake`. |
| `deltares_build_tools.warnings_as_errors` | `fortran-warnings-as-errors` | Turns Intel Fortran warnings in the MSBuild log into errors (Windows). Run via `src/cmake/compiler_options/compiler_warning_targets.cmake`. |
| `deltares_build_tools.dflowfm_bmi` | `generate-bmi` | Generates the D-Flow FM BMI functions from templates. Not part of the build yet; run manually through `src/engines_gpl/dflowfm/scripts/generate.cmd`. |
| `deltares_build_tools.build` | `build-delft3d` | Runs the Conan install and the CMake configure/build/install. `python build.py` in the repository root is a shim for it. |
| `deltares_build_tools.run_conan` | `run-conan` | Wrapper around the Conan CLI (initialize, update-lockfile, install, upload). `python run_conan.py` in the repository root is a shim for it. |

## Usage

```bash
uv sync --extra=dev
uv run fortran-styler --check --directory src
uv run pytest
```

The CMake build runs the tools with `${Python_EXECUTABLE} -m <module>` and `tools/build-tools/src` as working directory.
This only works for tools that use the standard library alone (the styler and `warnings_as_errors`), so building does not
require a virtual environment. Tools with third-party dependencies (`generate-bmi`) must be run with `uv run`.

`build-delft3d` and `run-conan` use the standard library and call the `conan` and `cmake` executables. The `python build.py`
and `python run_conan.py` shims in the repository root run them in the current Python and expect `conan` on the `PATH`, as before.
`uv run build-delft3d` instead uses the Conan version locked in `uv.lock`.
