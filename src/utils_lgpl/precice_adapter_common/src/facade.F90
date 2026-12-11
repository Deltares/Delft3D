module precice_adapter_facade
   use precice_adapter_interface, only: precice_adapter_interface_t
   use MessageHandling, only: mess, LEVEL_FATAL

   implicit none(type, external)

   private
   public :: precice_adapter_enable
   public :: precice_adapter_is_enabled
   public :: precice_adapter_set_adapter
   public :: precice_adapter_get_adapter
   public :: precice_adapter_interface_t

   logical :: is_enabled = .false. !< Whether the preCICE adapter is enabled.
   class(precice_adapter_interface_t), pointer :: adapter_instance => null() !< The registered adapter, owned by the facade.

contains

   !> Enable the preCICE adapter.
   subroutine precice_adapter_enable()
      is_enabled = .true.
   end subroutine precice_adapter_enable

   !> Check whether the preCICE adapter is enabled.
   function precice_adapter_is_enabled() result(enabled)
      logical :: enabled !< True if the preCICE adapter is enabled.
      enabled = is_enabled
   end function precice_adapter_is_enabled

   !> Register the concrete adapter of the engine. The adapter can only be registered once.
   !! The facade takes ownership of the adapter (no copy is made). Registering a second adapter is a fatal error.
   subroutine precice_adapter_set_adapter(adapter)
      class(precice_adapter_interface_t), pointer, intent(in) :: adapter !< Allocated concrete adapter of the engine.

      if (associated(adapter_instance)) then
         call mess(LEVEL_FATAL, "The preCICE adapter is already registered and cannot be replaced.")
      else
         adapter_instance => adapter
      end if
   end subroutine precice_adapter_set_adapter

   !> Get the registered adapter. Reports a fatal error if no adapter has been registered.
   function precice_adapter_get_adapter() result(adapter)
      class(precice_adapter_interface_t), pointer :: adapter !< The registered adapter.

      if (.not. associated(adapter_instance)) then
         call mess(LEVEL_FATAL, "The preCICE adapter is requested before it is registered.")
      else
         adapter => adapter_instance
      end if
   end function precice_adapter_get_adapter

end module precice_adapter_facade
