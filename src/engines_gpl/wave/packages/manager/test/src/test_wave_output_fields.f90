module test_wave_output_fields
   use assertions_gtest
   use precision, only: sp
   use swan_flow_grid_maps, only: grid, output_fields, alloc_output_fields, dealloc_output_fields

   implicit none(type, external)
   private
   public :: test_allocate_and_reuse_output_fields

contains

   !$gtest
   !> Allocate heap-based flow output fields and reuse them for changing SWAN grids.
   subroutine test_allocate_and_reuse_output_fields() bind(C)
      type(grid) :: wave_grid
      type(output_fields), dimension(:), allocatable :: fields

      allocate (fields(1))
      wave_grid%mmax = 2
      wave_grid%nmax = 3
      wave_grid%npts = 6
      fields(1)%n_outpars = 0

      call alloc_output_fields(wave_grid, fields(1))
      call f90_expect_eq(size(fields(1)%hs), 6, "Flow output fields are allocated on first use")
      call f90_expect_eq(size(fields(1)%add_out_vals), 0, "No additional output parameters are requested")

      fields(1)%hs = 5.0_sp
      fields(1)%dissip = 7.0_sp
      call alloc_output_fields(wave_grid, fields(1))
      call f90_expect_float_eq(maxval(abs(fields(1)%hs)), 0.0_sp, "Reused wave heights are reset")
      call f90_expect_float_eq(maxval(abs(fields(1)%dissip)), 0.0_sp, "Reused dissipation is reset")

      wave_grid%mmax = 3
      wave_grid%nmax = 2
      fields(1)%n_outpars = 2
      call alloc_output_fields(wave_grid, fields(1))
      call f90_expect_eq(size(fields(1)%hs, 1), 3, "Output fields follow the new grid width")
      call f90_expect_eq(size(fields(1)%hs, 2), 2, "Output fields follow the new grid height")
      call f90_expect_eq(size(fields(1)%dissip, 3), 4, "All dissipation components remain available")
      call f90_expect_eq(size(fields(1)%add_out_vals, 3), 2, "Additional output values are resized")
      call f90_expect_eq(size(fields(1)%add_out_names), 2, "Additional output names are resized")
      call dealloc_output_fields(fields(1))

      fields(1)%n_outpars = 0
      call alloc_output_fields(wave_grid, fields(1))
      call f90_expect_eq(size(fields(1)%hs), 6, "Output fields can be allocated again after cleanup")
      call dealloc_output_fields(fields(1))
   end subroutine test_allocate_and_reuse_output_fields

end module test_wave_output_fields
