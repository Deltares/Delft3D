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
   public :: precice_adapter_check_sync_moment
   public :: precice_adapter_read
   public :: precice_adapter_write
   public :: precice_adapter_finalize
   public :: precice_adapter_interface_t

   logical :: is_enabled = .false. !< Whether the preCICE adapter is enabled.
   logical :: is_initialized = .false. !< Whether the registered adapter was initialized successfully.
   logical :: is_sync_moment = .false. !< Whether the last checked engine time step is a synchronization moment.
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

   !> Check whether the engine time step that was just completed is a synchronization moment.
   !! The check itself is implemented by the concrete adapter.
   !! The result is stored until the next call and
   !! decides whether precice_adapter_read and precice_adapter_write do anything. Because only this check
   !! can set it, reading and writing are no-ops for a disabled, unregistered or uninitialized adapter.
   !! Call this once per engine time step, before reading and/or writing.
   subroutine precice_adapter_check_sync_moment(timestep)
      real(kind=dp), intent(in) :: timestep !< Engine time step [s].

      is_sync_moment = .false.
      if (.not. is_enabled) then
         return
      end if

      ! An initialized adapter is always registered.
      if (.not. is_initialized) then
         call mess(LEVEL_FATAL, "The preCICE adapter cannot be checked before it is initialized.")
         return
      end if

      call adapter_instance%check_sync_moment(timestep, is_sync_moment)
   end subroutine precice_adapter_check_sync_moment

   !> Read the data of the other participants into the engine, if this is a synchronization moment.
   subroutine precice_adapter_read()
      if (.not. is_sync_moment) then
         return
      end if

      call mess(LEVEL_DEBUG, "Reading data from preCICE.")
      call adapter_instance%read_data()
   end subroutine precice_adapter_read

   !> Write the data of the engine and advance the coupling to the next window, if this is a synchronization moment.
   !! The synchronization moment stays valid until the next check,
   !! so a read after the write in the same engine time step (write -> read order) is still done.
   subroutine precice_adapter_write()
      if (.not. is_sync_moment) then
         return
      end if

      call mess(LEVEL_DEBUG, "Writing data to preCICE.")
      call adapter_instance%write_data()
   end subroutine precice_adapter_write

   !> Finalize and deallocate the registered adapter if coupling is enabled.
   !! All other pointers to the adapter become invalid. The enabled flag is unchanged.
   subroutine precice_adapter_finalize()
      if (.not. is_enabled .or. .not. associated(adapter_instance)) then
         return
      end if

      call adapter_instance%finalize()
      deallocate (adapter_instance)
      is_initialized = .false.
      is_sync_moment = .false.
   end subroutine precice_adapter_finalize

end module precice_adapter_facade
