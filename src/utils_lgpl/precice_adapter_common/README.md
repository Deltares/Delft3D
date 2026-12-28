# preCICE adapter library

The `precice_adapter_common` library contains the generic parts of the preCICE adapters.
Each engine adds a concrete builder and a concrete adapter.

```text
engine code
  ├─ enables the facade: precice_adapter_enable()
  ├─ builds its concrete adapter with its own builder once all settings are known
  ├─ registers the adapter at the facade: precice_adapter_register(adapter)
  ├─ initializes it with precice_adapter_initialize(status, failure_status)
  ├─ checks once per engine time step whether data must be exchanged: precice_adapter_check_sync_moment(timestep)
  ├─ exchanges data in the order of the engine, both only act at a synchronization moment:
  │    precice_adapter_read() and precice_adapter_write() (write also advances preCICE)
  └─ finalizes it with precice_adapter_finalize()

precice_adapter_facade (facade.F90)
  ├─ remembers whether coupling is enabled
  ├─ owns the registered adapter (takes ownership of the pointer, no copy; only one adapter can be registered at a time)
  ├─ remembers the result of the synchronization check and only reads and writes at a synchronization moment
  └─ dispatches lifecycle operations through the abstract interface

precice_adapter_interface (interface.F90)
  └─ abstract contract: initialize(success), check_sync_moment(timestep, is_sync_moment),
     read_data(), write_data() (includes the preCICE advance), finalize
```

The order of read and write is up to the engine, so engines that compute before exchanging
(D-Flow FM: run -> write -> read) and engines that exchange before computing (D-Waves: read -> run -> write)
use the same adapter. Between two `precice_adapter_check_sync_moment` calls the synchronization moment stays valid,
also after a write that advanced preCICE, so a read after a write is still done.
How the synchronization moment is determined is implemented by the concrete adapter:
D-Flow FM sums its time steps and reaches it at the end of the preCICE time window,
the steady state D-Waves always returns true.

A concrete adapter extends `precice_adapter_interface_t`. How it is built is up to the engine.
When enabled, the facade finalizes and deallocates a registered adapter, invalidating all other pointers to it.
Finalization is safe even if initialization failed or no adapter was registered, and does not change the enabled flag.
When disabled, lifecycle operations do nothing. Initialization preserves an existing nonzero model status and
otherwise sets it to the supplied nonzero failure status if adapter initialization fails.
When enabled, initialization reports a fatal error if no adapter is registered,
and the synchronization check reports one if the adapter was not successfully initialized.
Reading and writing only act at a synchronization moment, which only the check can set, so they do nothing otherwise.
An adapter reports known initialization failures through `success` and must safely finalize even if initialization failed.
The preCICE Fortran bindings do not return a status, so `success` cannot report failures inside those calls.

## Export declared capabilities

Both executables can write a declaration-only JSON snapshot without model input
or preCICE initialization:

```text
dflowfm --export-precice-capabilities fm-capabilities.json
wave --export-precice-capabilities dwaves-capabilities.json
```

On Windows use `dflowfm-cli.exe` and `wave.exe` (the build target is `wave_exe`).
Run the export option by itself with one output filename. It replaces that file;
missing arguments and IO failures produce a diagnostic and nonzero exit status.

The shared `precice_adapter_capabilities` module defines `mesh_t`, `quantity_t`,
the `DIRECTION_READ` and `DIRECTION_WRITE` constants, and JSON reader and writer APIs. Each
engine supplies declarations from its own adapter;
there is no source-code parser, model inspection or separate tool-side catalogue.
Default participant and mesh names are also used by runtime construction.

### JSON reader and writer

The Fortran module converts the declarations to C-interoperable records and
calls the C interface in `src/capabilities_json.h`. Its C++ implementation uses
the direct Conan dependency `nlohmann_json` to serialize the snapshot. Fortran
copies the returned UTF-8 JSON and releases the C-allocated buffer before
writing the file; the C interface does not perform file IO. Its length-delimited
strings preserve embedded NUL characters, and invalid UTF-8 is rejected.
The C and Fortran record layouts and fixed name lengths must remain consistent.

`read_capabilities` reads a file, and `parse_capabilities_json` parses a JSON
string. Both return the participant, version, mesh and quantity declarations,
including their `is_active` flags. They require format version 1 and the fields
and types emitted by the writer; malformed JSON, duplicate keys, missing fields
and values too large for the Fortran records fail with a diagnostic. On failure
the data outputs are unallocated. The reader does not check declarations against
an engine's catalogue or apply the flags to an adapter.

`write_capabilities` returns serialization and IO failures through `success` and
`error_message`, and the CLI reports them with a nonzero exit status. It
serializes before opening the destination, so a serialization failure does not
replace an existing file. Callers of `capabilities_to_json` can request the
same status and diagnostic; without `success`, serialization failure is reported
and terminates execution. The JSON contents retain format version 1, though
whitespace may differ from earlier exports.

### Snapshot format

Format version 1 contains:

| Field | Contents |
| --- | --- |
| `format_version` | JSON format version, currently `1` |
| `participant` | Default preCICE participant name |
| `version` | Engine version/build identification |
| `meshes` | Mesh declarations: `name`, `dimensions`, `provided`, and `is_active` |
| `quantities` | Exchange declarations: `name`, `mesh`, `direction`, and `is_active` |

Each quantity entry describes one read or write on a mesh. A quantity used on
multiple meshes has a separate entry for each exchange. The export reports the
`is_active` flag of each mesh and exchange as given. The flags default to
`.false.` and the export commands do not select a coupling, so their output
lists every declared mesh and exchange as `"is_active": false`. The export lists
the full declared catalogue; it does not include implementation-readiness
status. Participants may be at different stages of connecting the declared
exchanges to runtime paths.

FM exports three meshes and 49 exchange entries, including `C01` through `C10`
on both the 3D and source/sink meshes, and six 2D fields written for D-Waves
(surface and depth-averaged velocity, wind velocity and three vegetation fields).
D-Flow FM also declares eight wave-read exchanges whose runtime dispatch is not
connected yet. D-Waves currently exports its first-grid mesh and an empty
quantity list: its data exchange routines are placeholders. A declaration does
not guarantee availability in a particular model (for example, 3D fields require
layers).

This snapshot is metadata for users and future coupling tools, **not yet** a runtime
adapter configuration or preCICE XML. Editing `is_active` currently has no effect
on model execution. Applying selections, aliasing, generic
exchange loops and Meta-Configurator translation are not implemented here.
