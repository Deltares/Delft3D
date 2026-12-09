module test_dflowfm_io_generated
   use precision, only: dp
   use m_dflowfm_io, only: MduModel
   use test_dflowfm_io_core, only: MINIMAL_MDU, terminate_on_error
   implicit none(type, external)
   private

   public :: test_generated_io_usage

contains

   !$gtest
   subroutine test_generated_io_usage() bind(C)
      type(MduModel) :: model
      logical :: success
      integer :: layers
      real(kind=dp) :: min_fraction
      character(len=:), allocatable :: program

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)
      call model%set_error_handler(terminate_on_error)

      layers = model%get_geometry_kmx()

      call model%set_general_program("Generated API example")
      call model%set_geometry_kmx(5)
      call model%set_geometry_dxwuimin2d(0.25_dp)

      program = model%get_general_program()
      layers = model%get_geometry_kmx()
      min_fraction = model%get_geometry_dxwuimin2d()
   end subroutine test_generated_io_usage

end module test_dflowfm_io_generated
