module dflowfm_io_generated
   use, intrinsic :: iso_fortran_env, only: int64, real64
   use dflowfm_io_core, only: MduModelCore, &
                             mdu_get_string_core, mdu_get_string_enum_core, mdu_get_bool_core, &
                             mdu_get_path_core, mdu_get_path_list_core, mdu_get_double_core, &
                             mdu_get_int_enum_core, mdu_get_int_core, mdu_get_double_list_core, mdu_get_datetime_core, &
                             mdu_set_string_core, mdu_set_string_enum_core, mdu_set_bool_core, &
                             mdu_set_path_core, mdu_set_path_list_core, mdu_set_double_core, &
                             mdu_set_int_enum_core, mdu_set_int_core, mdu_set_double_list_core, mdu_set_datetime_core
   implicit none(type, external)
   private

   type, extends(MduModelCore), public :: MduModel
   contains
      procedure :: get_general_program
      procedure :: get_general_filetype
      procedure :: get_general_pathsrelativetoparent
      procedure :: get_geometry_netfile
      procedure :: get_geometry_drypointsfile
      procedure :: get_geometry_dxwuimin2d
      procedure :: get_geometry_bedlevtype
      procedure :: get_geometry_kmx
      procedure :: get_geometry_stretchcoef
      procedure :: get_time_refdate

      procedure :: set_general_program
      procedure :: set_general_filetype
      procedure :: set_general_pathsrelativetoparent
      procedure :: set_geometry_netfile
      procedure :: set_geometry_drypointsfile
      procedure :: set_geometry_dxwuimin2d
      procedure :: set_geometry_bedlevtype
      procedure :: set_geometry_kmx
      procedure :: set_geometry_stretchcoef
      procedure :: set_time_refdate
   end type MduModel

contains

   function get_general_program(model) result(value)
      class(MduModel), intent(in) :: model
      character(len=:), allocatable :: value
      call mdu_get_string_core(model, "general.program", value)
   end function get_general_program

   function get_general_filetype(model) result(value)
      class(MduModel), intent(in) :: model
      character(len=:), allocatable :: value
      call mdu_get_string_enum_core(model, "general.fileType", value)
   end function get_general_filetype

   function get_general_pathsrelativetoparent(model) result(value)
      class(MduModel), intent(in) :: model
      logical :: value
      call mdu_get_bool_core(model, "general.pathsRelativeToParent", value)
   end function get_general_pathsrelativetoparent

   function get_geometry_netfile(model) result(value)
      class(MduModel), intent(in) :: model
      character(len=:), allocatable :: value
      call mdu_get_path_core(model, "geometry.netFile", value)
   end function get_geometry_netfile

   function get_geometry_drypointsfile(model) result(values)
      class(MduModel), intent(in) :: model
      character(len=:), dimension(:), allocatable :: values
      call mdu_get_path_list_core(model, "geometry.dryPointsFile", values)
   end function get_geometry_drypointsfile

   function get_geometry_dxwuimin2d(model) result(value)
      class(MduModel), intent(in) :: model
      real(kind=real64) :: value
      call mdu_get_double_core(model, "geometry.dxWuiMin2D", value)
   end function get_geometry_dxwuimin2d

   function get_geometry_bedlevtype(model) result(value)
      class(MduModel), intent(in) :: model
      integer :: value
      call mdu_get_int_enum_core(model, "geometry.bedLevType", value)
   end function get_geometry_bedlevtype

   function get_geometry_kmx(model) result(value)
      class(MduModel), intent(in) :: model
      integer :: value
      call mdu_get_int_core(model, "geometry.kmx", value)
   end function get_geometry_kmx

   function get_geometry_stretchcoef(model) result(values)
      class(MduModel), intent(in) :: model
      real(kind=real64), dimension(:), allocatable :: values
      call mdu_get_double_list_core(model, "geometry.stretchCoef", values)
   end function get_geometry_stretchcoef

   function get_time_refdate(model, has_value) result(epoch)
      class(MduModel), intent(in) :: model
      logical, intent(out) :: has_value
      integer(kind=int64) :: epoch
      call mdu_get_datetime_core(model, "time.refDate", epoch, has_value)
   end function get_time_refdate

   subroutine set_general_program(model, value)
      class(MduModel), intent(in) :: model
      character(len=*), intent(in) :: value
      call mdu_set_string_core(model, "general.program", value)
   end subroutine set_general_program

   subroutine set_general_filetype(model, value)
      class(MduModel), intent(in) :: model
      character(len=*), intent(in) :: value
      call mdu_set_string_enum_core(model, "general.fileType", value)
   end subroutine set_general_filetype

   subroutine set_general_pathsrelativetoparent(model, value)
      class(MduModel), intent(in) :: model
      logical, intent(in) :: value
      call mdu_set_bool_core(model, "general.pathsRelativeToParent", value)
   end subroutine set_general_pathsrelativetoparent

   subroutine set_geometry_netfile(model, value)
      class(MduModel), intent(in) :: model
      character(len=*), intent(in) :: value
      call mdu_set_path_core(model, "geometry.netFile", value)
   end subroutine set_geometry_netfile

   subroutine set_geometry_drypointsfile(model, values)
      class(MduModel), intent(in) :: model
      character(len=*), dimension(:), intent(in) :: values
      call mdu_set_path_list_core(model, "geometry.dryPointsFile", values)
   end subroutine set_geometry_drypointsfile

   subroutine set_geometry_dxwuimin2d(model, value)
      class(MduModel), intent(in) :: model
      real(kind=real64), intent(in) :: value
      call mdu_set_double_core(model, "geometry.dxWuiMin2D", value)
   end subroutine set_geometry_dxwuimin2d

   subroutine set_geometry_bedlevtype(model, value)
      class(MduModel), intent(in) :: model
      integer, intent(in) :: value
      call mdu_set_int_enum_core(model, "geometry.bedLevType", value)
   end subroutine set_geometry_bedlevtype

   subroutine set_geometry_kmx(model, value)
      class(MduModel), intent(in) :: model
      integer, intent(in) :: value
      call mdu_set_int_core(model, "geometry.kmx", value)
   end subroutine set_geometry_kmx

   subroutine set_geometry_stretchcoef(model, values)
      class(MduModel), intent(in) :: model
      real(kind=real64), dimension(:), intent(in) :: values
      call mdu_set_double_list_core(model, "geometry.stretchCoef", values)
   end subroutine set_geometry_stretchcoef

   subroutine set_time_refdate(model, epoch, has_value)
      class(MduModel), intent(in) :: model
      integer(kind=int64), intent(in) :: epoch
      logical, intent(in) :: has_value
      call mdu_set_datetime_core(model, "time.refDate", epoch, has_value)
   end subroutine set_time_refdate

end module dflowfm_io_generated
