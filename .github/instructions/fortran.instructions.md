---
applyTo: "src/engines_gpl/**/*.{f,f90,F,F90},src/utils_gpl/**/*.{f,f90,F,F90},src/utils_lgpl/**/*.{f,f90,F,F90}"
---

# Fortran review guidelines (Delft3D kernels)

These guidelines apply to Fortran sources under `src/engines_gpl/`,
`src/utils_gpl/`, and `src/utils_lgpl/`. Focus code review comments on issues
that are likely to cause bugs, numerical problems, or long-term maintenance
pain.

## Correctness

- Flag `real`/`double precision` mismatches. Numeric kinds should use the
  project's `dp` or `sp` kind parameters from the `precision` module.
- Literal constants used in floating-point expressions must carry the kind
  suffix (e.g. `1.0_dp`, not `1.0` or `1.0d0`) to avoid silent precision loss.
- Check that `intent(in)`, `intent(out)`, `intent(inout)` is declared on every
  dummy argument, and that `intent(out)` arguments are actually assigned on
  every code path.
- Watch for uninitialized locals, especially arrays and derived-type components. 
  Do not rely on compiler zero-initialization.

## Numerical

- Flag division without a guard against zero or near-zero denominators.
- Flag equality comparisons between floating-point values; use `comparereal`
  from the `precision_basics` module.
- Flag mixed-mode arithmetic (integer / real).
- Flag loss-of-significance patterns such as subtracting nearly equal quantities.

## Modules

- Modules should use `implicit none(type, external)`. When this is present in the module, 
  discourage use of `implicit none` in functions and subroutines.
- Modules should use `private` by default, exposing only what is needed with `public ::`.

## Declarations

- Declare array shapes with the `dimension` attribute before `::`, for dummy arguments,
  local variables, derived-type components, allocatables, pointers, and fixed-size arrays.
  For example, use `real(kind=dp), dimension(:), intent(in) :: values` instead of
  `real(kind=dp), intent(in) :: values(:)`.
- Do not use single-line `if` statements. Use a block `if ... then` construct terminated
  by `end if`, even when the body contains only one statement.
- Declare each dummy argument with `intent(in)`, `intent(out)`, or `intent(inout)` on its own line, even when arguments share a type and intent. For example, write `integer, intent(in) :: layer` and `integer, intent(in) :: timestep` as separate declarations, not `integer, intent(in) :: layer, timestep`.

## Documentation

- Flag missing docstrings for *new* public functions, submodules, module variables, types,
  interfaces and dummy arguments. Use Fortran 
  [Doxygen](https://www.doxygen.nl/manual/docblocks.html#fortranblocks)
  style docstrings. E.g. `!>` before procedures, and `!<` after dummy arguments.

## Backward compatibility

- Warn against public API breaking signature changes in `src/utils_gpl` or `src/utils_lgpl`. 
  This code is shared. If the source branch name does not start with the `all/` prefix, warn 
  the author to rename the branch to use an `all/` branch instead.
- Input file formats (`.mdu`, `.ext`, `.bc`, `.pol`, `.xyn`, DIMR XML, etc.)
  must remain readable. Warn against any keyword rename or default change that would
  break existing user input.

## What NOT to comment on

- Do not request docstring or comment additions on code that was not changed by the author.

## Naming conventions

For all new code that is added to the project, follow these naming conventions:
- Names should be descriptive and follow a consistent style.
- Module names should be in `lower_snake_case`. They do not have a `m_`/`_m` prefix or suffix.
- Derived type names should be in `PascalCase` (each word capitalized without underscores). They do not have a `t_`/`_t` prefix or suffix.
- Variable names should be in `lower_snake_case`.
- Procedure names should be in `lower_snake_case` and start with a verb in imperative form.
- Constant (parameter attribute) names should be in `UPPER_SNAKE_CASE`.
- Variable doxygen strings should use the `!<` syntax immediately after the variable declaration. If the variable has a unit, include it at the start of the doxygen string in square brackets ([unit]).
- To emphasize that a variable has no meaningful unit (e.g., an integer counter), use `[-]` at the start of the doxygen string. For dimensionless (physical) variables (such as the Reynolds and Prandtl numbers), use `[1]`.
- We want to limit the use of abbreviations in names, except for well-known acronyms. The following abbreviations have a code-base wide acceptance:

| Abbreviation | Full name |
| --- | --- |
| `avg`   | `average` |
| `coef`  | `coefficient` |
| `const` | `constant` |
| `cumul` | `cumulative` |
| `diff`  | `difference` |
| `frac`  | `fraction` |
| `id`    | `identifier` |
| `idx`   | `index` |
| `inv`   | `inverse` |
| `max`   | `maximum` |
| `min`   | `minimum` |
| `num`   | `number`, `number of` |
| `tol`   | `tolerance` |

- More abbreviations may be sparsely added as needed, however new abbreviations cannot be confused with other names in the scope and their meaning should be clear and unambiguous.
- The following prefixes and suffixes have a code-base wide accepted meaning:

| Prefix/suffix | Meaning |
| --- | --- |
| `test_` | Unit test prefix. Can only be used in unit tests. |
| `_0` | Previous time step or iteration. |
| `_1` | Current time step or iteration. |
| `_s` | Horizontal location specifier: quantity is located on the water level points (cell center). |
| `_u` | Horizontal location specifier: quantity is located on the velocity points (flow links). |
| `_w` | Vertical location specifier: quantity is located on vertical cell interfaces. |
| `_ws`, `_wu` | Location specifiers can be combined. Quantity is located on vertical cell interfaces and horizontal cell centers (`_ws`) or on vertical cell interfaces and horizontal flow links (`_wu`). |
