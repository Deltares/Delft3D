module test_precice_capabilities
   use assertions_gtest, only: f90_expect_eq, f90_expect_true, f90_expect_false, f90_expect_streq
   use precice_adapter_capabilities, only: mesh_t, quantity_t, capabilities_to_json, write_capabilities, &
                                           DIRECTION_READ, DIRECTION_WRITE

   implicit none(type, external)
   private

contains

   !$gtest
   !> The export reports the `is_active` flag of every mesh and exchange as given, for both values.
   subroutine test_export_reports_is_active() bind(C)
      type(mesh_t), dimension(1) :: meshes
      type(quantity_t), dimension(2) :: quantities
      character(len=:), allocatable :: json

      meshes = [mesh_t(name='cells', dimensions=2)]
      quantities = [quantity_t(standard_name='level', mesh_name='cells', direction=DIRECTION_WRITE), &
                    quantity_t(standard_name='another_level', mesh_name='cells', direction=DIRECTION_READ)]
      call f90_expect_false(meshes(1)%is_active, 'Declared meshes are inactive by default')
      call f90_expect_false(any(quantities%is_active), 'Declared quantities are inactive by default')

      json = capabilities_to_json('fm', 'test', meshes, quantities)
      call f90_expect_true(index(json, '"provided": true,'//achar(10)//'      "is_active": false') > 0, &
                           'Inactive mesh is exported as inactive')
      call f90_expect_true(index(json, '"name": "level",'//achar(10)//'      "mesh": "cells",'//achar(10)// &
         '      "direction": "write",'//achar(10)//'      "is_active": false') > 0, 'Inactive quantity is exported as inactive')

      meshes(1)%is_active = .true.
      quantities(2)%is_active = .true.
      json = capabilities_to_json('fm', 'test', meshes, quantities)
      call f90_expect_true(index(json, '"provided": true,'//achar(10)//'      "is_active": true') > 0, &
                           'Active mesh is exported as active')
      call f90_expect_true(index(json, '"name": "level",'//achar(10)//'      "mesh": "cells",'//achar(10)// &
         '      "direction": "write",'//achar(10)//'      "is_active": false') > 0, 'Inactive quantity stays inactive')
      call f90_expect_true(index(json, '"name": "another_level",'//achar(10)//'      "mesh": "cells",'//achar(10)// &
         '      "direction": "read",'//achar(10)//'      "is_active": true') > 0, 'Active quantity is exported as active')
      call f90_expect_eq(index(json, 'implemented'), 0, 'Export has no implementation-status field')
   end subroutine test_export_reports_is_active

   !$gtest
   !> JSON quoting and empty quantity lists are valid for metadata-only adapters.
   subroutine test_export_escaping_and_empty_quantities() bind(C)
      type(mesh_t), dimension(1) :: meshes
      type(quantity_t), dimension(0) :: quantities
      character(len=:), allocatable :: json

      meshes = [mesh_t(name='received', dimensions=2, provided=.false.)]
      json = capabilities_to_json('a"b'//achar(92)//achar(10), 'test', meshes, quantities)
      call f90_expect_true(index(json, '"participant": "a'//achar(92)//'"b'// &
         achar(92)//achar(92)//achar(92)//'n"') > 0, 'JSON string escaping')
      call f90_expect_true(index(json, '"provided": false') > 0, 'Received mesh ownership')
      call f90_expect_true(index(json, '"quantities": []') > 0, 'Empty quantity array')
   end subroutine test_export_escaping_and_empty_quantities

   !$gtest
   !> The C interface preserves embedded NULs and reports invalid UTF-8 rather than emitting invalid JSON.
   subroutine test_export_c_interface_strings() bind(C)
      type(mesh_t), dimension(1) :: meshes
      type(quantity_t), dimension(0) :: quantities
      character(len=:), allocatable :: json, error_message
      logical :: success

      meshes(1)%name = 'a'//achar(0)//'b'
      json = capabilities_to_json('fm', 'test', meshes, quantities, success, error_message)
      call f90_expect_true(success, 'Embedded NUL is serialized')
      call f90_expect_true(index(json, '"name": "a'//achar(92)//'u0000b"') > 0, 'NUL is not truncated')
      meshes(1)%name = achar(255)
      json = capabilities_to_json('fm', 'test', meshes, quantities, success, error_message)
      call f90_expect_false(success, 'Invalid UTF-8 fails')
      call f90_expect_true(len(error_message) > 0, 'Serialization failure reports a diagnostic')
   end subroutine test_export_c_interface_strings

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
