module test_precice_capabilities
   use assertions_gtest, only: f90_expect_eq, f90_expect_true, f90_expect_false, f90_expect_streq
   use precice_adapter_capabilities, only: mesh_t, quantity_t, capabilities_to_json, write_capabilities, &
                                           DIRECTION_READ, DIRECTION_WRITE

   implicit none(type, external)
   private

contains

   !$gtest
   !> Exported selections are enabled independently of runtime activity.
   subroutine test_export_ignores_runtime_activity() bind(C)
      type(mesh_t), dimension(1) :: meshes
      type(quantity_t), dimension(2) :: quantities
      character(len=:), allocatable :: before, after

      meshes = [mesh_t(name='cells', dimensions=2)]
      quantities = [quantity_t(standard_name='level', mesh_name='cells', direction=DIRECTION_WRITE), &
                    quantity_t(standard_name='another_level', mesh_name='cells', direction=DIRECTION_READ)]
      call f90_expect_false(meshes(1)%is_active, 'Declared meshes are inactive by default')
      call f90_expect_false(any(quantities%is_active), 'Declared quantities are inactive by default')
      before = capabilities_to_json('fm', 'test', meshes, quantities)
      meshes%is_active = .true.
      quantities%is_active = .true.
      after = capabilities_to_json('fm', 'test', meshes, quantities)
      call f90_expect_streq(before, after, 'Export ignores runtime activity')
      call f90_expect_true(index(before, '"provided": true, "is_active": true') > 0, 'Mesh is enabled in the export')
      call f90_expect_true(index(before, '"name": "level", "mesh": "cells", '// &
         '"direction": "write", "is_active": true') > 0, 'Inactive runtime quantity is exported as enabled')
      call f90_expect_true(index(before, '"name": "another_level", "mesh": "cells", '// &
         '"direction": "read", "is_active": true') > 0, 'Declared read exchange is exported')
      call f90_expect_eq(index(before, 'implemented'), 0, 'Export has no implementation-status field')
   end subroutine test_export_ignores_runtime_activity

   !$gtest
   !> JSON quoting and empty quantity lists are valid for metadata-only adapters.
   subroutine test_export_escaping_and_empty_quantities() bind(C)
      type(mesh_t), dimension(1) :: meshes
      type(quantity_t), dimension(0) :: quantities
      character(len=:), allocatable :: json

      meshes = [mesh_t(name='received', dimensions=2, provided=.false.)]
      json = capabilities_to_json('a"b'//achar(92)//achar(10), 'test', meshes, quantities)
      call f90_expect_true(index(json, '"participant": "a'//achar(92)//'"b'// &
         achar(92)//achar(92)//achar(92)//'u000A"') > 0, 'JSON string escaping')
      call f90_expect_true(index(json, '"provided": false') > 0, 'Received mesh ownership')
      call f90_expect_true(index(json, '"quantities": ['//achar(10)//'  ]') > 0, 'Empty quantity array')
   end subroutine test_export_escaping_and_empty_quantities

   !$gtest
   !> An invalid output path reports failure rather than a successful export.
   subroutine test_export_invalid_output_path() bind(C)
      type(mesh_t), dimension(0) :: meshes
      type(quantity_t), dimension(0) :: quantities
      logical :: success
      character(len=:), allocatable :: error_message

      call write_capabilities('', 'fm', 'test', meshes, quantities, success, error_message)
      call f90_expect_false(success, 'Empty output path fails')
      call f90_expect_true(len(error_message) > 0, 'IO error is returned to the caller')
   end subroutine test_export_invalid_output_path

end module test_precice_capabilities
