# Delft3D build tools

Python tools that are used while building Delft3D, or that developers run manually.
They share one `pyproject.toml` and one `uv.lock`, so third-party dependencies are declared in a single place.

Scripts that belong to one specific library, are used only by TeamCity (see `ci/python`), or are used only by the TestBench
(see `test/deltares_testbench`) do not live here.

## Contents

| Package / module | Entry point | Purpose |
|---|---|---|
| `deltares_build_tools.fortran_styler` | `fortran-styler` | Fortran style checker/converter. See its [README](src/deltares_build_tools/fortran_styler/README.md). Run during the build via `src/cmake/compiler_options/fortran_styler.cmake`. |
| `deltares_build_tools.warnings_as_errors` | `fortran-warnings-as-errors` | Turns Intel Fortran warnings in the MSBuild log into errors (Windows). Run via `src/cmake/compiler_options/compiler_warning_targets.cmake`. |
| `deltares_build_tools.dflowfm_bmi` | `generate-bmi` | Generates the D-Flow FM BMI functions from templates. Not part of the build yet; run manually through `src/engines_gpl/dflowfm/scripts/generate.cmd`. |

## Usage

```bash
cd tools/build-tools
uv sync --extra=dev
uv run fortran-styler --check --directory ../../src
uv run pytest
```

The CMake build runs the tools with `${Python_EXECUTABLE} -m <module>` and `tools/build-tools/src` as working directory.
This only works for tools that use the standard library alone (the styler and `warnings_as_errors`), so building does not
require a virtual environment. Tools with third-party dependencies (`generate-bmi`) must be run with `uv run`.
