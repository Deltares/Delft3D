!> Declaration-only metadata and JSON export shared by the engine adapters.
!! The export lists every declared mesh and exchange and reports each `is_active` flag as given.
!! The flags default to `.false.`; adapters do not yet apply selections read from JSON.
module precice_adapter_capabilities
   use, intrinsic :: iso_c_binding, only: c_char, c_int, c_size_t, c_ptr, c_null_char, c_f_pointer

   implicit none(type, external)

   private
   public :: mesh_t, quantity_t, capabilities_to_json, write_capabilities, parse_capabilities_json, read_capabilities
   public :: DIRECTION_READ, DIRECTION_WRITE

   integer, parameter :: MAX_NAME_LENGTH = 50

   !> Exchange direction from the declaring participant: data it receives.
   character(len=*), parameter :: DIRECTION_READ = 'read'
   !> Exchange direction from the declaring participant: data it sends.
   character(len=*), parameter :: DIRECTION_WRITE = 'write'

   !> A declared preCICE mesh, independent of model geometry.
   type :: mesh_t
      character(kind=c_char, len=MAX_NAME_LENGTH) :: name = '' !< Default preCICE mesh name.
      integer :: dimensions = 0 !< Number of spatial dimensions.
      logical :: provided = .true. !< Whether the participant provides the mesh rather than receiving it.
      logical :: is_active = .false. !< Whether the mesh is active; written to the export as given.
   end type mesh_t

   !> A declared quantity exchanged on one mesh in one direction.
   type :: quantity_t
      character(kind=c_char, len=MAX_NAME_LENGTH) :: standard_name = '' !< preCICE data name.
      logical :: is_active = .false. !< Whether the exchange is active; written to the export as given.
      character(kind=c_char, len=MAX_NAME_LENGTH) :: mesh_name = '' !< Default mesh for this exchange.
      character(len=5) :: direction = '' !< `DIRECTION_READ` or `DIRECTION_WRITE`.
   end type quantity_t

   type, bind(C) :: MeshJson
      character(kind=c_char), dimension(MAX_NAME_LENGTH) :: name
      integer(c_size_t) :: name_length
      integer(c_int) :: dimensions, provided, is_active
   end type MeshJson

   type, bind(C) :: QuantityJson
      character(kind=c_char), dimension(MAX_NAME_LENGTH) :: name, mesh
      character(kind=c_char), dimension(5) :: direction
      integer(c_size_t) :: name_length, mesh_length, direction_length
      integer(c_int) :: is_active
   end type QuantityJson

   type, bind(C) :: CapabilitiesJsonView
      type(c_ptr) :: participant
      integer(c_size_t) :: participant_length
      type(c_ptr) :: version
      integer(c_size_t) :: version_length
      type(c_ptr) :: meshes
      integer(c_size_t) :: mesh_count
      type(c_ptr) :: quantities
      integer(c_size_t) :: quantity_count
   end type CapabilitiesJsonView

   interface
      function serialize_capabilities(participant, participant_length, version, version_length, meshes, mesh_count, &
                                      quantities, quantity_count, output, output_length, error, error_size) &
                                      bind(C, name="precice_capabilities_to_json") result(status)
         import :: c_char, c_int, c_size_t, c_ptr, MeshJson, QuantityJson
         character(kind=c_char), dimension(*), intent(in) :: participant
         integer(c_size_t), value, intent(in) :: participant_length
         character(kind=c_char), dimension(*), intent(in) :: version
         integer(c_size_t), value, intent(in) :: version_length
         type(MeshJson), dimension(*), intent(in) :: meshes
         integer(c_size_t), value, intent(in) :: mesh_count
         type(QuantityJson), dimension(*), intent(in) :: quantities
         integer(c_size_t), value, intent(in) :: quantity_count
         type(c_ptr), intent(out) :: output
         integer(c_size_t), intent(out) :: output_length
         character(kind=c_char), dimension(*), intent(out) :: error
         integer(c_size_t), value, intent(in) :: error_size
         integer(c_int) :: status
      end function serialize_capabilities

      subroutine free_json(output) bind(C, name="precice_free_json")
         import :: c_ptr
         type(c_ptr), value, intent(in) :: output
      end subroutine free_json

      function parse_json(input, input_length, output, view, error, error_size) &
         bind(C, name="precice_parse_capabilities") result(status)
         import :: c_char, c_int, c_size_t, c_ptr, CapabilitiesJsonView
         character(kind=c_char), dimension(*), intent(in) :: input
         integer(c_size_t), value, intent(in) :: input_length
         type(c_ptr), intent(out) :: output
         type(CapabilitiesJsonView), intent(out) :: view
         character(kind=c_char), dimension(*), intent(out) :: error
         integer(c_size_t), value, intent(in) :: error_size
         integer(c_int) :: status
      end function parse_json

      subroutine free_capabilities(output) bind(C, name="precice_free_capabilities")
         import :: c_ptr
         type(c_ptr), value, intent(in) :: output
      end subroutine free_capabilities
   end interface

contains

   !> Serialize all declared meshes and exchanges, reporting each `is_active` flag as given.
   !! When success is absent, a serialization failure is reported and terminates execution.
   !! @return JSON snapshot of the declared meshes and directional quantity exchanges.
   function capabilities_to_json(participant, version, meshes, quantities, success, error_message) result(json)
      use, intrinsic :: iso_fortran_env, only: error_unit
      character(len=*), intent(in) :: participant !< Default participant name.
      character(len=*), intent(in) :: version !< Engine build/version identification.
      type(mesh_t), dimension(:), intent(in) :: meshes !< Declared meshes, without vertices.
      type(quantity_t), dimension(:), intent(in) :: quantities !< All declared quantities.
      logical, optional, intent(out) :: success !< Whether serialization succeeded.
      character(len=:), allocatable, optional, intent(out) :: error_message !< Serialization diagnostic.
      character(len=:), allocatable :: json

      type(MeshJson), dimension(size(meshes)) :: mesh_entries
      type(QuantityJson), dimension(size(quantities)) :: quantity_entries
      character(kind=c_char), dimension(2048) :: error
      character(kind=c_char), dimension(:), pointer :: output_chars
      type(c_ptr) :: output
      integer(c_size_t) :: output_length
      integer(c_int) :: status
      integer :: i, j
      character(len=:), allocatable :: diagnostic

      do i = 1, size(meshes)
         call pack_json_string(meshes(i)%name, mesh_entries(i)%name, mesh_entries(i)%name_length)
         mesh_entries(i)%dimensions = int(meshes(i)%dimensions, c_int)
         mesh_entries(i)%provided = merge(1_c_int, 0_c_int, meshes(i)%provided)
         mesh_entries(i)%is_active = merge(1_c_int, 0_c_int, meshes(i)%is_active)
      end do
      do i = 1, size(quantities)
         call pack_json_string(quantities(i)%standard_name, quantity_entries(i)%name, quantity_entries(i)%name_length)
         call pack_json_string(quantities(i)%mesh_name, quantity_entries(i)%mesh, quantity_entries(i)%mesh_length)
         call pack_json_string(quantities(i)%direction, quantity_entries(i)%direction, quantity_entries(i)%direction_length)
         quantity_entries(i)%is_active = merge(1_c_int, 0_c_int, quantities(i)%is_active)
      end do
      status = serialize_capabilities(participant//c_null_char, int(len(participant), c_size_t), &
                                      version//c_null_char, int(len(version), c_size_t), &
                                      mesh_entries, int(size(meshes), c_size_t), quantity_entries, &
                                      int(size(quantities), c_size_t), output, output_length, error, int(size(error), c_size_t))
      diagnostic = ''
      if (status /= 0) then
         diagnostic = unpack_c_error(error)
      else if (output_length > int(huge(0), c_size_t)) then
         call free_json(output)
         diagnostic = 'Serialized capabilities are too large.'
         status = -1_c_int
      end if
      if (present(success)) then
         success = status == 0
      end if
      if (present(error_message)) then
         error_message = diagnostic
      end if
      if (status /= 0) then
         if (.not. present(success)) then
            write (error_unit, '(a)') 'Cannot serialize preCICE capabilities: '//diagnostic
            error stop 1
         end if
         json = ''
         return
      end if
      call c_f_pointer(output, output_chars, [int(output_length)])
      allocate (character(len=int(output_length)) :: json)
      do j = 1, len(json)
         json(j:j) = output_chars(j)
      end do
      call free_json(output)
   end function capabilities_to_json

   !> Write a capability snapshot; the caller must report any returned serialization or IO error.
   subroutine write_capabilities(filename, participant, version, meshes, quantities, success, error_message)
      character(len=*), intent(in) :: filename !< Output JSON path.
      character(len=*), intent(in) :: participant !< Default participant name.
      character(len=*), intent(in) :: version !< Engine build/version identification.
      type(mesh_t), dimension(:), intent(in) :: meshes !< Declared meshes.
      type(quantity_t), dimension(:), intent(in) :: quantities !< All declared quantities.
      logical, intent(out) :: success !< Whether writing and closing succeeded.
      character(len=:), allocatable, intent(out) :: error_message !< Diagnostic on failure.

      integer :: unit, status, close_status
      character(len=1024) :: io_message
      character(len=:), allocatable :: json
      logical :: serialized

      success = .false.
      error_message = ''
      if (len_trim(filename) == 0) then
         error_message = 'Output filename is empty.'
         return
      end if
      json = capabilities_to_json(participant, version, meshes, quantities, serialized, error_message)
      if (.not. serialized) then
         return
      end if
      open (newunit=unit, file=filename, status='replace', action='write', iostat=status, iomsg=io_message)
      if (status /= 0) then
         error_message = trim(io_message)
         return
      end if
      write (unit, '(a)', iostat=status, iomsg=io_message) json
      if (status /= 0) then
         error_message = trim(io_message)
         close (unit, iostat=close_status)
         return
      end if
      close (unit, iostat=status, iomsg=io_message)
      if (status /= 0) then
         error_message = trim(io_message)
         return
      end if
      success = .true.
   end subroutine write_capabilities

   !> Parse a version-1 JSON snapshot without applying it to an adapter.
   !! On failure all data outputs are unallocated; the caller must report error_message.
   subroutine parse_capabilities_json(json, participant, version, meshes, quantities, success, error_message)
      character(len=*), intent(in) :: json !< UTF-8 JSON snapshot.
      character(len=:), allocatable, intent(out) :: participant !< Participant name.
      character(len=:), allocatable, intent(out) :: version !< Engine version.
      type(mesh_t), dimension(:), allocatable, intent(out) :: meshes !< Parsed meshes.
      type(quantity_t), dimension(:), allocatable, intent(out) :: quantities !< Parsed exchanges.
      logical, intent(out) :: success !< Whether parsing succeeded.
      character(len=:), allocatable, intent(out) :: error_message !< Diagnostic on failure.

      type(CapabilitiesJsonView) :: view
      type(MeshJson), dimension(:), pointer :: mesh_entries
      type(QuantityJson), dimension(:), pointer :: quantity_entries
      character(kind=c_char), dimension(2048) :: error
      type(c_ptr) :: snapshot
      integer(c_int) :: status
      integer :: i, j

      success = .false.
      error_message = ''
      status = parse_json(json//c_null_char, int(len(json), c_size_t), snapshot, view, error, int(size(error), c_size_t))
      if (status /= 0) then
         error_message = unpack_c_error(error)
         return
      end if
      if (view%participant_length > int(huge(0), c_size_t) .or. view%version_length > int(huge(0), c_size_t) .or. &
          view%mesh_count > int(huge(0), c_size_t) .or. view%quantity_count > int(huge(0), c_size_t)) then
         error_message = 'Parsed capabilities are too large.'
         call free_capabilities(snapshot)
         return
      end if
      call copy_c_string(view%participant, int(view%participant_length), participant)
      call copy_c_string(view%version, int(view%version_length), version)
      allocate (meshes(int(view%mesh_count)), quantities(int(view%quantity_count)))
      if (size(meshes) > 0) then
         call c_f_pointer(view%meshes, mesh_entries, [size(meshes)])
         do i = 1, size(meshes)
            do j = 1, int(mesh_entries(i)%name_length)
               meshes(i)%name(j:j) = mesh_entries(i)%name(j)
            end do
            meshes(i)%dimensions = int(mesh_entries(i)%dimensions)
            meshes(i)%provided = mesh_entries(i)%provided /= 0
            meshes(i)%is_active = mesh_entries(i)%is_active /= 0
         end do
      end if
      if (size(quantities) > 0) then
         call c_f_pointer(view%quantities, quantity_entries, [size(quantities)])
         do i = 1, size(quantities)
            do j = 1, int(quantity_entries(i)%name_length)
               quantities(i)%standard_name(j:j) = quantity_entries(i)%name(j)
            end do
            do j = 1, int(quantity_entries(i)%mesh_length)
               quantities(i)%mesh_name(j:j) = quantity_entries(i)%mesh(j)
            end do
            do j = 1, int(quantity_entries(i)%direction_length)
               quantities(i)%direction(j:j) = quantity_entries(i)%direction(j)
            end do
            quantities(i)%is_active = quantity_entries(i)%is_active /= 0
         end do
      end if
      call free_capabilities(snapshot)
      success = .true.
   end subroutine parse_capabilities_json

   !> Read and parse a version-1 JSON snapshot without applying it to an adapter.
   !! On failure all data outputs are unallocated; the caller must report error_message.
   subroutine read_capabilities(filename, participant, version, meshes, quantities, success, error_message)
      character(len=*), intent(in) :: filename !< Input JSON path.
      character(len=:), allocatable, intent(out) :: participant !< Participant name.
      character(len=:), allocatable, intent(out) :: version !< Engine version.
      type(mesh_t), dimension(:), allocatable, intent(out) :: meshes !< Parsed meshes.
      type(quantity_t), dimension(:), allocatable, intent(out) :: quantities !< Parsed exchanges.
      logical, intent(out) :: success !< Whether reading and parsing succeeded.
      character(len=:), allocatable, intent(out) :: error_message !< Diagnostic on failure.

      character(len=:), allocatable :: json
      character(len=1024) :: io_message
      integer(c_size_t) :: file_size
      integer :: unit, status, close_status

      success = .false.
      error_message = ''
      if (len_trim(filename) == 0) then
         error_message = 'Input filename is empty.'
         return
      end if
      open (newunit=unit, file=filename, status='old', action='read', access='stream', form='unformatted', &
            iostat=status, iomsg=io_message)
      if (status /= 0) then
         error_message = trim(io_message)
         return
      end if
      inquire (unit=unit, size=file_size, iostat=status, iomsg=io_message)
      if (status /= 0) then
         error_message = trim(io_message)
         close (unit, iostat=close_status)
         return
      end if
      if (file_size < 0 .or. file_size > int(huge(0), c_size_t)) then
         error_message = 'Input JSON file size is not supported.'
         close (unit, iostat=close_status)
         return
      end if
      allocate (character(len=int(file_size)) :: json)
      if (file_size > 0) then
         read (unit, iostat=status, iomsg=io_message) json
         if (status /= 0) then
            error_message = trim(io_message)
            close (unit, iostat=close_status)
            return
         end if
      end if
      close (unit, iostat=status, iomsg=io_message)
      if (status /= 0) then
         error_message = trim(io_message)
         return
      end if
      call parse_capabilities_json(json, participant, version, meshes, quantities, success, error_message)
   end subroutine read_capabilities

   subroutine copy_c_string(address, length, value)
      type(c_ptr), intent(in) :: address
      integer, intent(in) :: length
      character(len=:), allocatable, intent(out) :: value
      character(kind=c_char), dimension(:), pointer :: characters
      integer :: i

      allocate (character(len=length) :: value)
      if (length > 0) then
         call c_f_pointer(address, characters, [length])
         do i = 1, length
            value(i:i) = characters(i)
         end do
      end if
   end subroutine copy_c_string

   function unpack_c_error(error) result(message)
      character(kind=c_char), dimension(:), intent(in) :: error
      character(len=:), allocatable :: message
      integer :: i

      message = ''
      do i = 1, size(error)
         if (error(i) == c_null_char) then
            exit
         end if
         message = message//error(i)
      end do
   end function unpack_c_error

   subroutine pack_json_string(value, buffer, length)
      character(kind=c_char, len=*), intent(in) :: value
      character(kind=c_char), dimension(:), intent(out) :: buffer
      integer(c_size_t), intent(out) :: length
      integer :: i

      buffer = c_null_char
      length = int(len_trim(value), c_size_t)
      do i = 1, int(length)
         buffer(i) = value(i:i)
      end do
   end subroutine pack_json_string

end module precice_adapter_capabilities
