# preCICE adapter library

The `precice_adapter_common` library contains the generic parts of the preCICE adapters.
Each engine adds a concrete builder and a concrete adapter.

```text
engine code
  ├─ enables the facade: precice_adapter_enable()
  ├─ builds its concrete adapter with its own builder once all settings are known
  ├─ registers the adapter at the facade: precice_adapter_register(adapter)
  ├─ initializes it with precice_adapter_initialize()
  ├─ updates it with precice_adapter_update(timestep)
  └─ finalizes it with precice_adapter_finalize()

precice_adapter_facade (facade.F90)
  ├─ remembers whether coupling is enabled
  ├─ owns the registered adapter (takes ownership of the pointer, no copy; only one adapter can be registered at a time)
  └─ dispatches lifecycle operations through the abstract interface

precice_adapter_interface (interface.F90)
  └─ abstract lifecycle contract: initialize, update(timestep), finalize
```

A concrete adapter extends `precice_adapter_interface_t`. How it is built is up to the engine.
When enabled, the facade finalizes and deallocates the initialized adapter, invalidating all other pointers to it.
When disabled, initialization, update, and finalization do nothing.
When enabled, these operations report a fatal error if no adapter is registered.
Finalization does not change the enabled flag. The lifecycle interface does not currently report
initialization success, so callers must only finalize an initialized participant.
