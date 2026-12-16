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
      procedure(update_interface), deferred :: update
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

      !> Advance the coupling by one engine time step.
      subroutine update_interface(self, timestep)
         use precision, only: dp
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self
         real(kind=dp), intent(in) :: timestep !< Engine time step [s].
      end subroutine update_interface

      !> Finalize the preCICE participant.
      subroutine finalize_interface(self)
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self
      end subroutine finalize_interface

   end interface

end module precice_adapter_interface
