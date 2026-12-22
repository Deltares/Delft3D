module test_bedform_grainsizes
   use assertions_gtest, only: f90_expect_eq, f90_expect_true, f90_expect_false, f90_expect_near, f90_expect_streq
   use precision, only: fp
   use m_bedform_io, only: fm_initbedformpar, fm_parse_bedform_grainsizes
   use m_bedform_data, only: bedformpar_type
   use m_flowgeom, only: ndx
   use grid_dimens_module, only: griddimtype, simplegrid_dimens, MESH_UNSTRUCTURED
   use properties, only: prop_set
   use tree_structures, only: tree_data, tree_create, tree_destroy

   implicit none(type, external)
   private

contains

   !$gtest
   !> Trachytopes without a bedform file have valid grain sizes and numeric descriptions.
   subroutine test_bedform_without_file() bind(C)
      type(bedformpar_type) :: bfmpar
      logical :: error

      call initialize_bedform(bfmpar, error)
      if (error) then
         return
      end if
      call f90_expect_false(bfmpar%spatial_bedform)
      call f90_expect_eq(size(bfmpar%bedformD50), 1)
      call f90_expect_eq(size(bfmpar%bedformD90), 1)
      call f90_expect_near(bfmpar%bedformD50(1), 0.0002_fp, 1.0e-12_fp)
      call f90_expect_near(bfmpar%bedformD90(1), 0.0003_fp, 1.0e-12_fp)
      call check_numeric_description(bfmpar%flnmD50_description, 0.0002_fp)
      call check_numeric_description(bfmpar%flnmD90_description, 0.0003_fp)
      call release_bedform(bfmpar)
   end subroutine test_bedform_without_file

   !$gtest
   !> Exercise all missing/scalar/XYZ combinations, including repeated resizing and default resets.
   subroutine test_bedform_grainsize_combinations() bind(C)
      character(len=*), parameter :: d50_file = 'bedform_grainsizes/d50.xyz'
      character(len=*), parameter :: d90_file = 'bedform_grainsizes/d90.xyz'
      type(bedformpar_type) :: bfmpar
      type(griddimtype) :: grid
      type(tree_data), pointer :: block
      real(fp), dimension(3) :: expected_d50, expected_d90
      logical :: error, spatial
      integer :: d50_case, d90_case, array_size

      call initialize_bedform(bfmpar, error)
      if (error) then
         return
      end if
      call initialize_grid(grid)
      do d50_case = 0, 2
         do d90_case = 0, 2
            call tree_create('bedform', block)
            expected_d50 = 0.0002_fp
            select case (d50_case)
            case (1)
               call prop_set(block, 'bedform', 'BdfD50', '0.0004')
               expected_d50 = 0.0004_fp
            case (2)
               call prop_set(block, 'bedform', 'BdfD50', d50_file)
               expected_d50 = [0.0004_fp, 0.0006_fp, 0.0008_fp]
            end select
            expected_d90 = 1.5_fp * expected_d50
            select case (d90_case)
            case (1)
               call prop_set(block, 'bedform', 'BdfD90', '0.0009')
               expected_d90 = 0.0009_fp
            case (2)
               call prop_set(block, 'bedform', 'BdfD90', d90_file)
               expected_d90 = [0.0010_fp, 0.0012_fp, 0.0014_fp]
            end select

            call fm_parse_bedform_grainsizes(6, block, bfmpar, grid, error)
            call tree_destroy(block)
            call f90_expect_false(error, 'Grain-size combination should be read successfully')
            if (error) then
               cycle
            end if
            spatial = d50_case == 2 .or. d90_case == 2
            array_size = 1
            if (spatial) then
               array_size = 3
            end if
            call f90_expect_eq(bfmpar%spatial_bedform, spatial)
            call f90_expect_eq(size(bfmpar%bedformD50), array_size)
            call f90_expect_eq(size(bfmpar%bedformD90), array_size)
            if (size(bfmpar%bedformD50) == array_size .and. size(bfmpar%bedformD90) == array_size) then
               call f90_expect_near(bfmpar%bedformD50, expected_d50(:array_size), 1.0e-12_fp)
               call f90_expect_near(bfmpar%bedformD90, expected_d90(:array_size), 1.0e-12_fp)
            end if
            if (d50_case == 2) then
               call f90_expect_streq(trim(bfmpar%flnmD50_description), d50_file)
            else
               call check_numeric_description(bfmpar%flnmD50_description, expected_d50(1))
            end if
            if (d90_case == 2) then
               call f90_expect_streq(trim(bfmpar%flnmD90_description), d90_file)
            else if (d90_case == 0 .and. d50_case == 2) then
               call f90_expect_streq(trim(bfmpar%flnmD90_description), '1.5 * BdfD50')
            else
               call check_numeric_description(bfmpar%flnmD90_description, expected_d90(1))
            end if
         end do
      end do
      call release_bedform(bfmpar)
      deallocate (grid%nmglobal, grid%celltype, grid%xz, grid%yz, grid%nmbnd)
   end subroutine test_bedform_grainsize_combinations

   !$gtest
   !> Invalid scalar values, missing files and undefined XYZ values must report an error.
   subroutine test_bedform_grainsize_errors() bind(C)
      character(len=6), dimension(2), parameter :: keys = ['BdfD50', 'BdfD90']
      character(len=40), dimension(3), parameter :: values = [character(len=40) :: &
                                                            'not_a_number', 'bedform_grainsizes/missing.xyz', &
                                                            'bedform_grainsizes/invalid.xyz']
      type(bedformpar_type) :: bfmpar
      type(griddimtype) :: grid
      type(tree_data), pointer :: block
      logical :: error
      integer :: key_index, value_index

      call initialize_bedform(bfmpar, error)
      if (error) then
         return
      end if
      call initialize_grid(grid)
      do key_index = 1, size(keys)
         do value_index = 1, size(values)
            call tree_create('bedform', block)
            call prop_set(block, 'bedform', keys(key_index), trim(values(value_index)))
            call fm_parse_bedform_grainsizes(6, block, bfmpar, grid, error)
            call f90_expect_true(error, 'Invalid grain-size input must not be accepted')
            call tree_destroy(block)
         end do
      end do
      call release_bedform(bfmpar)
      deallocate (grid%nmglobal, grid%celltype, grid%xz, grid%yz, grid%nmbnd)
   end subroutine test_bedform_grainsize_errors

   subroutine initialize_grid(grid)
      type(griddimtype), intent(out) :: grid

      call simplegrid_dimens(grid, 3, 1)
      grid%meshtype = MESH_UNSTRUCTURED
      allocate (grid%xz(3), grid%yz(3), grid%nmbnd(0, 2))
      grid%xz = [0.0_fp, 1.0_fp, 0.0_fp]
      grid%yz = [0.0_fp, 0.0_fp, 1.0_fp]
   end subroutine initialize_grid

   subroutine initialize_bedform(bfmpar, error)
      type(bedformpar_type), intent(out) :: bfmpar
      logical, intent(out) :: error
      integer :: saved_ndx

      saved_ndx = ndx
      ndx = 3
      call fm_initbedformpar(bfmpar, error)
      ndx = saved_ndx
      call f90_expect_false(error, 'Bedform initialization should succeed')
   end subroutine initialize_bedform

   subroutine check_numeric_description(description, expected)
      character(len=*), intent(in) :: description
      real(fp), intent(in) :: expected
      real(fp) :: value
      integer :: status

      read (description, *, iostat=status) value
      call f90_expect_eq(status, 0, 'Description should contain a numeric grain size')
      if (status == 0) then
         call f90_expect_near(value, expected, 1.0e-12_fp)
      end if
   end subroutine check_numeric_description

   subroutine release_bedform(bfmpar)
      type(bedformpar_type), intent(inout) :: bfmpar

      deallocate (bfmpar%bedformD50, bfmpar%bedformD90, bfmpar%kdpar, bfmpar%rksr, bfmpar%rksmr, bfmpar%rksd)
   end subroutine release_bedform

end module test_bedform_grainsizes
