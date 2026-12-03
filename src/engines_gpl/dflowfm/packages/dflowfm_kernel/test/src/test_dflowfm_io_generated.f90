module test_dflowfm_io_generated
   use precision, only: dp
   use dflowfm_io, only: MduModel
   use dflowfm_io_generated, only: mdu_get_general_program, mdu_get_geometry_kmx, mdu_get_geometry_dxwuimin2d, &
                                 mdu_set_general_program, mdu_set_geometry_kmx, mdu_set_geometry_dxwuimin2d
   use test_dflowfm_io, only: MINIMAL_MDU, terminate_on_error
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

      layers = mdu_get_geometry_kmx(model)

      call mdu_set_general_program(model, "Generated API example")
      call mdu_set_geometry_kmx(model, 5)
      call mdu_set_geometry_dxwuimin2d(model, 0.25_dp)

      program = mdu_get_general_program(model)
      layers = mdu_get_geometry_kmx(model)
      min_fraction = mdu_get_geometry_dxwuimin2d(model)
   end subroutine test_generated_io_usage

end module test_dflowfm_io_generated
