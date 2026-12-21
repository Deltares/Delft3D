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
| `deltares_build_tools.clang_format_all` | `clang-format-all` | Runs `clang-format` on all C/C++ sources in `src`. |
| `deltares_build_tools.fix_copyright` | `python -m deltares_build_tools.fix_copyright` | Updates copyright headers in the current directory. |

## Usage

```bash
cd tools/build-tools
uv sync --extra=dev
uv run fortran-styler --check --directory ../../src
uv run pytest
```

The CMake build runs the tools with `${Python_EXECUTABLE} -m <module>` and `tools/build-tools/src` as working directory.
This only works while the tools use the standard library alone: the package currently has no runtime dependencies,
so building does not require a virtual environment.
