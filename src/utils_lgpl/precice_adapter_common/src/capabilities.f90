!> Declaration-only metadata and JSON export shared by the engine adapters.
!! Exported selections default to active and are independent of runtime activity.
!! The exported JSON is not currently read back by the adapters.
module precice_adapter_capabilities
   use, intrinsic :: iso_c_binding, only: c_char

   implicit none(type, external)

   private
   public :: mesh_t, quantity_t, capabilities_to_json, write_capabilities

   integer, parameter :: MAX_NAME_LENGTH = 50

   !> A declared preCICE mesh, independent of model geometry.
   type :: mesh_t
      character(kind=c_char, len=MAX_NAME_LENGTH) :: name = '' !< Default preCICE mesh name.
      integer :: dimensions = 0 !< Number of spatial dimensions.
      logical :: provided = .true. !< Whether the participant provides the mesh rather than receiving it.
   end type mesh_t

   !> A declared quantity; activity is runtime state, independent of the exported selection.
   type :: quantity_t
      character(kind=c_char, len=MAX_NAME_LENGTH) :: standard_name = '' !< preCICE data name.
      logical :: is_active = .false. !< Runtime activity; not used to select exported declarations.
      logical :: implemented = .true. !< Whether the exchange is connected to the runtime path.
      character(kind=c_char, len=MAX_NAME_LENGTH) :: mesh_name = '' !< Default mesh for this exchange.
      character(len=5) :: direction = '' !< Exchange direction from the participant: 'read' or 'write'.
   end type quantity_t

contains

   !> Serialize all declarations with selections enabled, regardless of runtime activity.
   !! @return JSON snapshot of the declared meshes and directional quantity exchanges.
   function capabilities_to_json(participant, version, meshes, quantities) result(json)
      character(len=*), intent(in) :: participant !< Default participant name.
      character(len=*), intent(in) :: version !< Engine build/version identification.
      type(mesh_t), dimension(:), intent(in) :: meshes !< Declared meshes, without vertices.
      type(quantity_t), dimension(:), intent(in) :: quantities !< All declared quantities.
      character(len=:), allocatable :: json

      character(len=16) :: dimensions
      character(len=1), parameter :: LF = achar(10)
      integer :: i

      json = '{'//LF//'  "format_version": 1,'//LF// &
             '  "participant": '//json_string(participant)//','//LF// &
             '  "version": '//json_string(version)//','//LF//'  "meshes": ['
      do i = 1, size(meshes)
         if (i > 1) then
            json = json//','
         end if
         write (dimensions, '(i0)') meshes(i)%dimensions
         json = json//LF//'    {"name": '//json_string(trim(meshes(i)%name))// &
                ', "dimensions": '//trim(dimensions)// &
                ', "provided": '//trim(merge('true ', 'false', meshes(i)%provided))// &
                ', "is_active": true}'
      end do
      json = json//LF//'  ],'//LF//'  "quantities": ['
      do i = 1, size(quantities)
         if (i > 1) then
            json = json//','
         end if
         json = json//LF//'    {"name": '//json_string(trim(quantities(i)%standard_name))// &
                ', "implemented": '//trim(merge('true ', 'false', quantities(i)%implemented))// &
                ', "mesh": '//json_string(trim(quantities(i)%mesh_name))// &
                ', "direction": '//json_string(trim(quantities(i)%direction))//', "is_active": true}'
      end do
      json = json//LF//'  ]'//LF//'}'
   end function capabilities_to_json

   !> Write a capability snapshot; the caller must report any returned IO error.
   subroutine write_capabilities(filename, participant, version, meshes, quantities, success, error_message)
      character(len=*), intent(in) :: filename !< Output JSON path.
      character(len=*), intent(in) :: participant !< Default participant name.
      character(len=*), intent(in) :: version !< Engine build/version identification.
      type(mesh_t), dimension(:), intent(in) :: meshes !< Declared meshes.
      type(quantity_t), dimension(:), intent(in) :: quantities !< All declared quantities.
      logical, intent(out) :: success !< Whether writing and closing succeeded.
      character(len=:), allocatable, intent(out) :: error_message !< IO diagnostic on failure.

      integer :: unit, status, close_status
      character(len=1024) :: io_message

      success = .false.
      error_message = ''
      open (newunit=unit, file=filename, status='replace', action='write', iostat=status, iomsg=io_message)
      if (status /= 0) then
         error_message = trim(io_message)
         return
      end if
      write (unit, '(a)', iostat=status, iomsg=io_message) &
         capabilities_to_json(participant, version, meshes, quantities)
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

   !> Quote a JSON string, including quotes, backslashes and control characters.
   function json_string(value) result(quoted)
      character(len=*), intent(in) :: value !< Unquoted string.
      character(len=:), allocatable :: quoted

      character(len=2) :: hex
      integer :: i, code

      quoted = '"'
      do i = 1, len(value)
         code = iachar(value(i:i))
         select case (code)
         case (34, 92)
            quoted = quoted//achar(92)//value(i:i)
         case (0:31)
            write (hex, '(z2.2)') code
            quoted = quoted//achar(92)//'u00'//hex
         case default
            quoted = quoted//value(i:i)
         end select
      end do
      quoted = quoted//'"'
   end function json_string

end module precice_adapter_capabilities
