# preCICE adapter library

The `precice_adapter_common` library contains the generic parts of the preCICE adapters.
Each engine adds a concrete builder and a concrete adapter.

```text
engine code
  ├─ enables the facade: precice_adapter_enable()
  ├─ builds its concrete adapter with its own builder once all settings are known
  ├─ registers the adapter at the facade: precice_adapter_set_adapter(adapter)
  └─ uses the adapter through precice_adapter_get_adapter() and the abstract interface

precice_adapter_facade (facade.F90)
  ├─ remembers whether coupling is enabled
  ├─ owns the registered adapter (takes ownership of the pointer, no copy; it can only be registered once)
  └─ exposes the abstract lifecycle interface

precice_adapter_interface (interface.F90)
  └─ abstract lifecycle contract: initialize, update(timestep), finalize
```

A concrete adapter extends `precice_adapter_interface_t`. How it is built is up to the engine.
