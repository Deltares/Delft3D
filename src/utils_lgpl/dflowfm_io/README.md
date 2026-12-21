# dflowfm_io

A C++ library for reading, writing, editing, and validating D-Flow Flexible Mesh (FM) kernel input files. The input file
format and the supported keywords are defined in a JSON specification file that serves as the single source of truth.
The provided C API with language bindings enables the integration into various tools and applications.

The dflowfm_io library offers functionality for:

- Reading files and validating their contents against the file specification.
- Reporting all validation issues in a single report with clear messages.
- Writing files in a consistent layout based on the file specification.
- Creating new files initialized with the default values from the file specification.
- Editing values with validation against the file specification.

The following specification files are currently available:

- MDU: [mdu.json](../../../file_specs/specifications/dflowfm/mdu.json)

## Architecture Overview

**Core Design**

The core is implemented in C++ and consists of three libraries:

- `dflowfm_ini_parser`: a generic library for parsing and formatting INI files, supporting all known Deltares formats.
  It provides an INI data model with a rich API for creating, accessing and editing sections and properties.
- `dflowfm_io`: the D-Flow FM specific library that validates and converts the parsed INI data using schema metadata
  generated from the file specifications, and stores the file contents as typed values in a dynamic property bag.
- `dflowfm_io_api`: a C API providing functions for loading and saving files, retrieving the issue report, and accessing
  and modifying values in the dynamic property bag.

The library distinguishes between two kinds of errors when loading a file:

- Syntax errors stop the loading immediately: if the file can't be parsed, there is no reliable content to validate.
- Schema validation and value conversion errors are collected in an issue report and reported together.

**Code Generation**

The C++ schema metadata is generated from the JSON specification at build time. This keeps the library in sync with
the specification without having to read the specification file at runtime.

**Interoperability**

Language bindings are available for:

- C#
- Fortran
- Python

Each binding consists of an interop layer that calls the C API, with a language-specific API on top of it.

## Building dflowfm_io

Prerequisites:

- CMake 3.26 or higher (required)
- A C++20 compatible compiler (required)
- Python 3 (required for code generation)
- Git (required)

### Building standalone

Follow the steps below to configure and build dflowfm_io standalone.

**Steps**

1. To configure under Windows with Visual Studio:

   ```cmd
   cmake -S <path-to-source-dir> -B <path-to-build-dir> -G "Visual Studio 17 2022"
   ```

   where

   - `<path-to-source-dir>` is the path to the dflowfm_io source directory.
   - `<path-to-build-dir>` is the path to the directory where the library is to be built.

2. To build the project's targets, use:

   ```cmd
   cmake --build <path-to-build-dir>
   ```

### Building as part of Delft3D

The library is also built and tested as part of the Delft3D CMake build. See the Delft3D
development documentation for instructions.

## Testing

To run all tests after building, use:

```cmd
ctest --test-dir <path-to-build-dir> --build-config <cfg>
```

where

- `<path-to-build-dir>` is the path to the directory where the library was built.
- `<cfg>` is the build type used during the build (e.g. `Debug` or `Release`).

To see more detailed output on failure, add `--output-on-failure`:

```cmd
ctest --test-dir <path-to-build-dir> --build-config <cfg> --output-on-failure
```
