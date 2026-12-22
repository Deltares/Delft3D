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
