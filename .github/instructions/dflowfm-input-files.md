---
applyTo: "test/deltares_testbench/data/cases/**/*.{mdu,ext,ini}"
---

# Input file guidelines

These input file guidelines apply to all ini-based input files of D-Flow FM with the extensions `.mdu`, `.ext`, and `.ini`.

## Naming conventions

- All keywords used in ini-based input files should always be written in `camelCase` (the first letter is lowercase, subsequent words are capitalized).
- Values for a keyword that is an enumeration type also use `camelCase` notation, with one exception: if the enum value starts with a given name, it should start with a capital letter. Example: `frictionType = Manning`.
- The chapters / section headers in ini-based input files should always be written in `PascalCase` (each word capitalized without underscores) and enclosed in square brackets.
