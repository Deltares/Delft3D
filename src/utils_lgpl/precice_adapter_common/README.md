# preCICE adapter library

The `precice_adapter_common` library contains the generic parts of the preCICE adapters.
Each engine adds a concrete builder and a concrete adapter.

```text
engine code
  ├─ enables the facade: precice_adapter_enable()
  ├─ builds its concrete adapter with its own builder once all settings are known
  ├─ registers the adapter at the facade: precice_adapter_register(adapter)
  ├─ initializes it with precice_adapter_initialize(status, failure_status)
  ├─ updates it with precice_adapter_update(timestep)
  └─ finalizes it with precice_adapter_finalize()

precice_adapter_facade (facade.F90)
  ├─ remembers whether coupling is enabled
  ├─ owns the registered adapter (takes ownership of the pointer, no copy; only one adapter can be registered at a time)
  └─ dispatches lifecycle operations through the abstract interface

precice_adapter_interface (interface.F90)
  └─ abstract lifecycle contract: initialize(success), update(timestep), finalize
```

A concrete adapter extends `precice_adapter_interface_t`. How it is built is up to the engine.
When enabled, the facade finalizes and deallocates a registered adapter, invalidating all other pointers to it.
Finalization is safe even if initialization failed or no adapter was registered, and does not change the enabled flag.
When disabled, lifecycle operations do nothing. Initialization preserves an existing nonzero model status and
otherwise sets it to the supplied nonzero failure status if adapter initialization fails.
When enabled, initialization and update report a fatal error if no adapter is registered.
Update also reports a fatal error if the adapter was not successfully initialized.
An adapter reports known initialization failures through `success` and must safely finalize even if initialization failed.
The preCICE Fortran bindings do not return a status, so `success` cannot report failures inside those calls.
