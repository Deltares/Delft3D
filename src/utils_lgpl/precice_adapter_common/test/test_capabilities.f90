module test_precice_capabilities
   use assertions_gtest, only: f90_assert_true, f90_expect_eq, f90_expect_true, f90_expect_false, f90_expect_streq
   use precice_adapter_capabilities, only: mesh_t, quantity_t, capabilities_to_json, write_capabilities, &
                                          parse_capabilities_json, read_capabilities, DIRECTION_READ, DIRECTION_WRITE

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

   !$gtest
   !> An FM-style JSON file preserves mesh metadata and independent read/write selections.
   subroutine test_read_fm_capabilities() bind(C)
      character(len=*), parameter :: filename = 'fm_capabilities.json'
      type(mesh_t), dimension(:), allocatable :: meshes
      type(quantity_t), dimension(:), allocatable :: quantities
      character(len=:), allocatable :: participant, version, error_message
      logical :: success

      call read_capabilities(filename, participant, version, meshes, quantities, success, error_message)
      if (.not. f90_assert_true(success, 'Read FM-style JSON: '//error_message)) then
         return
      end if
      call f90_expect_streq(participant, 'fm', 'Participant')
      call f90_expect_streq(version, 'test build', 'Version')
      if (.not. f90_assert_true(size(meshes) == 3 .and. size(quantities) == 3, 'Read all declarations')) then
         return
      end if
      call f90_expect_streq(trim(meshes(1)%name), 'fm_flow_cells', 'First mesh')
      call f90_expect_eq(meshes(1)%dimensions, 2, 'Mesh dimensions')
      call f90_expect_true(meshes(1)%provided .and. meshes(1)%is_active, 'Active provided mesh')
      call f90_expect_eq(meshes(2)%dimensions, 3, '3D mesh dimensions')
      call f90_expect_false(meshes(3)%provided, 'Received mesh')
      call f90_expect_streq(trim(quantities(1)%standard_name), 'sea_surface_height', 'Written quantity')
      call f90_expect_streq(trim(quantities(1)%direction), DIRECTION_WRITE, 'Write direction')
      call f90_expect_true(quantities(1)%is_active, 'Active write')
      call f90_expect_streq(trim(quantities(2)%standard_name), 'C01', 'Written constituent')
      call f90_expect_streq(trim(quantities(2)%mesh_name), 'fm_flow_cells_3d', 'Write mesh')
      call f90_expect_true(quantities(2)%direction == DIRECTION_WRITE .and. quantities(2)%is_active, 'Active write')
      call f90_expect_streq(trim(quantities(3)%standard_name), 'C01', 'Read constituent')
      call f90_expect_streq(trim(quantities(3)%mesh_name), 'sources_sinks_nodes', 'Read mesh')
      call f90_expect_true(quantities(3)%direction == DIRECTION_READ, 'Read direction')
      call f90_expect_false(quantities(3)%is_active, 'Inactive read')
      call read_capabilities('missing_fm_capabilities.json', participant, version, meshes, quantities, success, error_message)
      call f90_expect_false(success, 'Reading a missing file fails')
      call f90_expect_true(len(error_message) > 0, 'Missing file reports an IO diagnostic')
      call f90_expect_false(allocated(meshes), 'Missing file does not return earlier mesh data')
   end subroutine test_read_fm_capabilities

   !$gtest
   !> Meshes, directional exchanges, empty arrays and length-delimited strings survive a round trip.
   subroutine test_parse_capabilities_roundtrip() bind(C)
      type(mesh_t), dimension(2) :: input_meshes
      type(quantity_t), dimension(2) :: input_quantities
      type(mesh_t), dimension(:), allocatable :: meshes
      type(quantity_t), dimension(:), allocatable :: quantities
      character(len=:), allocatable :: json, participant, version, error_message
      integer :: i
      logical :: success

      input_meshes = [mesh_t(name='a'//achar(0)//'b', dimensions=3, is_active=.true.), &
                      mesh_t(name='sources_sinks_nodes', dimensions=2, provided=.false.)]
      input_quantities = [quantity_t(standard_name='C01', mesh_name=input_meshes(1)%name, &
                                     direction=DIRECTION_WRITE, is_active=.true.), &
                          quantity_t(standard_name='C01', mesh_name=input_meshes(2)%name, direction=DIRECTION_READ)]
      json = capabilities_to_json('f'//achar(0)//'m', 'test-'//achar(195)//achar(169), input_meshes, input_quantities)
      call parse_capabilities_json(json, participant, version, meshes, quantities, success, error_message)
      if (.not. f90_assert_true(success, 'Parse serialized snapshot: '//error_message)) then
         return
      end if
      call f90_expect_true(participant == 'f'//achar(0)//'m', 'Embedded participant NUL is preserved')
      call f90_expect_true(version == 'test-'//achar(195)//achar(169), 'UTF-8 version is preserved')
      if (.not. f90_assert_true(size(meshes) == 2 .and. size(quantities) == 2, 'All declarations round trip')) then
         return
      end if
      do i = 1, size(input_meshes)
         call f90_expect_true(meshes(i)%name == input_meshes(i)%name, 'Mesh name round trip')
         call f90_expect_eq(meshes(i)%dimensions, input_meshes(i)%dimensions, 'Mesh dimensions round trip')
         call f90_expect_true(meshes(i)%provided .eqv. input_meshes(i)%provided, 'Mesh ownership round trip')
         call f90_expect_true(meshes(i)%is_active .eqv. input_meshes(i)%is_active, 'Mesh active flag round trip')
      end do
      do i = 1, size(input_quantities)
         call f90_expect_true(quantities(i)%standard_name == input_quantities(i)%standard_name, 'Quantity name round trip')
         call f90_expect_true(quantities(i)%mesh_name == input_quantities(i)%mesh_name, 'Quantity mesh round trip')
         call f90_expect_true(quantities(i)%direction == input_quantities(i)%direction, 'Quantity direction round trip')
         call f90_expect_true(quantities(i)%is_active .eqv. input_quantities(i)%is_active, 'Quantity active flag round trip')
      end do
      json = capabilities_to_json('', '', input_meshes(1:1), input_quantities(1:0))
      call parse_capabilities_json(json, participant, version, meshes, quantities, success, error_message)
      if (.not. f90_assert_true(success, 'Parse snapshot with no quantities: '//error_message)) then
         return
      end if
      call f90_expect_true(size(meshes) == 1 .and. size(quantities) == 0, 'Empty quantity list')
      json = capabilities_to_json('', '', input_meshes(1:0), input_quantities(1:0))
      call parse_capabilities_json(json, participant, version, meshes, quantities, success, error_message)
      if (.not. f90_assert_true(success, 'Parse empty snapshot: '//error_message)) then
         return
      end if
      call f90_expect_eq(len(participant), 0, 'Empty participant')
      call f90_expect_true(size(meshes) == 0 .and. size(quantities) == 0, 'Empty declaration arrays')
   end subroutine test_parse_capabilities_roundtrip

   !$gtest
   !> Malformed and unrepresentable snapshots fail without returning partial data.
   subroutine test_parse_invalid_capabilities() bind(C)
      character(len=512), dimension(9), parameter :: invalid_inputs = [character(len=512) :: &
         '{', &
         '{"format_version":1,"participant":"'//achar(255)//'","version":"v","meshes":[],"quantities":[]}', &
         '{"format_version":2,"participant":"fm","version":"v","meshes":[],"quantities":[]}', &
         '{"format_version":1,"participant":"fm","version":"v","meshes":[],"quantities":[],"quantities":[]}', &
         '{"format_version":1,"participant":"fm","version":"v","meshes":[{"name":"x","dimensions":2,'// &
            '"provided":true,"is_active":"true"}],"quantities":[]}', &
         '{"format_version":1,"participant":"fm","version":"v","meshes":[{"name":"'//repeat('x', 51)// &
            '","dimensions":2,"provided":true,"is_active":true}],"quantities":[]}', &
         '{"format_version":1,"participant":"fm","version":"v","meshes":[{"name":"x","dimensions":2147483648,'// &
            '"provided":true,"is_active":true}],"quantities":[]}', &
         '{"format_version":1,"participant":"fm","version":"v","meshes":[{"name":"x","dimensions":2,'// &
            '"provided":true,"is_active":true,"is_active":false}],"quantities":[]}', &
         '{"format_version":1,"participant":"fm","version":"v","meshes":[],'// &
            '"quantities":[{"name":"x","mesh":"m","direction":"write"}]}']
      type(mesh_t), dimension(:), allocatable :: meshes
      type(quantity_t), dimension(:), allocatable :: quantities
      character(len=:), allocatable :: participant, version, error_message
      integer :: i
      logical :: success

      do i = 1, size(invalid_inputs)
         call parse_capabilities_json(trim(invalid_inputs(i)), participant, version, meshes, quantities, success, error_message)
         call f90_expect_false(success, 'Invalid JSON must fail')
         call f90_expect_true(len(error_message) > 0, 'Invalid JSON must report a diagnostic')
         call f90_expect_false(allocated(participant), 'No partial participant on failure')
         call f90_expect_false(allocated(version), 'No partial version on failure')
         call f90_expect_false(allocated(meshes), 'No partial meshes on failure')
         call f90_expect_false(allocated(quantities), 'No partial quantities on failure')
      end do
      call read_capabilities('', participant, version, meshes, quantities, success, error_message)
      call f90_expect_false(success, 'Empty input filename must fail')
      call f90_expect_true(len(error_message) > 0, 'Input path error must have a diagnostic')
   end subroutine test_parse_invalid_capabilities

end module test_precice_capabilities
