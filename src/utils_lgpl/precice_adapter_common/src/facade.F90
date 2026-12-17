module precice_adapter_facade
   use precice_adapter_interface, only: precice_adapter_interface_t
   use MessageHandling, only: mess, LEVEL_DEBUG, LEVEL_FATAL
   use precision, only: dp

   implicit none(type, external)

   private
   public :: precice_adapter_enable
   public :: precice_adapter_is_enabled
   public :: precice_adapter_register
   public :: precice_adapter_initialize
   public :: precice_adapter_update
   public :: precice_adapter_finalize
   public :: precice_adapter_interface_t

   logical :: is_enabled = .false. !< Whether the preCICE adapter is enabled.
   logical :: is_initialized = .false. !< Whether the registered adapter was initialized successfully.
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

   !> Register the concrete adapter of the engine.
   !! The facade takes ownership of the adapter (no copy is made). Registering another adapter before finalization is a fatal error.
   subroutine precice_adapter_register(adapter)
      class(precice_adapter_interface_t), pointer, intent(in) :: adapter !< Allocated concrete adapter of the engine.

      if (associated(adapter_instance)) then
         call mess(LEVEL_FATAL, "The preCICE adapter is already registered and cannot be replaced.")
         return
      end if

      adapter_instance => adapter
   end subroutine precice_adapter_register

   !> Initialize the registered adapter if coupling is enabled and model initialization succeeded.
   subroutine precice_adapter_initialize(status, failure_status)
      integer, intent(inout) :: status !< Model status: zero means success; existing errors are preserved.
      integer, intent(in) :: failure_status !< Nonzero model status to report an adapter initialization failure.

      if (.not. is_enabled .or. status /= 0) then
         return
      end if

      if (.not. associated(adapter_instance)) then
         call mess(LEVEL_FATAL, "The preCICE adapter cannot be initialized before it is registered.")
         status = failure_status
         return
      end if

      call adapter_instance%initialize(is_initialized)
      if (.not. is_initialized) then
         status = failure_status
      end if
   end subroutine precice_adapter_initialize

   !> Update the registered adapter for one engine time step if coupling is enabled.
   subroutine precice_adapter_update(timestep)
      real(kind=dp), intent(in) :: timestep !< Engine time step [s].

      if (.not. is_enabled) then
         return
      end if

      if (.not. associated(adapter_instance)) then
         call mess(LEVEL_FATAL, "The preCICE adapter cannot be updated before it is registered.")
         return
      end if

      if (.not. is_initialized) then
         call mess(LEVEL_FATAL, "The preCICE adapter cannot be updated before it is initialized.")
         return
      end if

      call mess(LEVEL_DEBUG, "Updating preCICE adapter.")
      call adapter_instance%update(timestep)
   end subroutine precice_adapter_update

   !> Finalize and deallocate the registered adapter if coupling is enabled.
   !! All other pointers to the adapter become invalid. The enabled flag is unchanged.
   subroutine precice_adapter_finalize()
      if (.not. is_enabled) then
         return
      end if

      if (.not. associated(adapter_instance)) then
         return
      end if

      call adapter_instance%finalize()
      deallocate (adapter_instance)
      is_initialized = .false.
   end subroutine precice_adapter_finalize

end module precice_adapter_facade
