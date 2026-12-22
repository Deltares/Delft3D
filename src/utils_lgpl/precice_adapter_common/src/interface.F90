!> Abstract lifecycle contract of a preCICE adapter.
!! Concrete adapters of the engines extend `precice_adapter_interface_t`.
module precice_adapter_interface

   implicit none(type, external)

   private
   public :: precice_adapter_interface_t

   !> Abstract preCICE adapter: the operations an engine needs to drive a coupling.
   type, abstract :: precice_adapter_interface_t
   contains
      procedure(initialize_interface), deferred :: initialize
      procedure(check_sync_moment_interface), deferred :: check_sync_moment
      procedure(read_data_interface), deferred :: read_data
      procedure(write_data_interface), deferred :: write_data
      procedure(finalize_interface), deferred :: finalize
   end type

   abstract interface
      !> Create and initialize the preCICE participant.
      subroutine initialize_interface(self, success)
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self
         logical, intent(out) :: success !< Whether adapter initialization completed successfully.
      end subroutine initialize_interface

      !> Determine whether data must be exchanged after the engine time step that was just completed (synchronization moment).
      !! Called once per engine time step. How this is decided is up to the concrete adapter:
      !! a transient engine can track the time against the coupling window, a steady state engine can always return true.
      !! An adapter that tracks time restarts it when write_data advanced the coupling.
      subroutine check_sync_moment_interface(self, timestep, is_sync_moment)
         use precision, only: dp
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self
         real(kind=dp), intent(in) :: timestep !< Engine time step [s].
         logical, intent(out) :: is_sync_moment !< True if data must be exchanged now.
      end subroutine check_sync_moment_interface

      !> Read the data of the other participants from preCICE into the engine.
      !! Only called at a synchronization moment (see the facade).
      subroutine read_data_interface(self)
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self
      end subroutine read_data_interface

      !> Write the data of the engine to preCICE and advance the coupling to the next window.
      !! Only called at a synchronization moment (see the facade).
      subroutine write_data_interface(self)
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self
      end subroutine write_data_interface

      !> Finalize the preCICE participant.
      subroutine finalize_interface(self)
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self
      end subroutine finalize_interface

   end interface

end module precice_adapter_interface
