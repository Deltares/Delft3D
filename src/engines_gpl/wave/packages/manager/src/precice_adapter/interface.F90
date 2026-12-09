!> @file interface.F90
!! @brief Abstract lifecycle interface for the D-Waves preCICE adapter.
module wave_precice_adapter_interface

   implicit none(type, external)

   private
   public :: precice_adapter_interface_t

   !> @brief Abstract contract for a preCICE adapter.
   !! Defines the initialization, timestep update and finalization operations.
   type, abstract :: precice_adapter_interface_t
   contains
      !> @brief Initialize the adapter.
      procedure(initialize_function_interface), deferred :: initialize
      !> @brief Update the adapter for a model timestep.
      !! @param[in] timestep Model timestep.
      procedure(update_function_interface), deferred :: update
      !> @brief Finalize the adapter.
      procedure(finalize_function_interface), deferred :: finalize
   end type

   interface
      !> @brief Deferred procedure interface for adapter initialization.
      subroutine initialize_function_interface(self)
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self !< Adapter instance.
      end subroutine initialize_function_interface

      !> @brief Deferred procedure interface for a model timestep update.
      subroutine update_function_interface(self, timestep)
         use precision, only: dp
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self !< Adapter instance.
         real(kind=dp), intent(in) :: timestep !< Model timestep.
      end subroutine update_function_interface

      !> @brief Deferred procedure interface for adapter finalization.
      subroutine finalize_function_interface(self)
         import precice_adapter_interface_t
         implicit none(type, external)

         class(precice_adapter_interface_t), intent(inout) :: self !< Adapter instance.
      end subroutine finalize_function_interface

   end interface

end module wave_precice_adapter_interface
