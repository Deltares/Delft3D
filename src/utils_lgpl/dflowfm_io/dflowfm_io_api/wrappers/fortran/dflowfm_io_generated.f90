module dflowfm_io_generated
   use, intrinsic :: iso_fortran_env, only: int64, real64
   use dflowfm_io, only: MduModel
   implicit none(type, external)
   private

   public :: mdu_get_general_program, mdu_get_general_filetype, mdu_get_general_pathsrelativetoparent
   public :: mdu_get_geometry_netfile, mdu_get_geometry_drypointsfile, mdu_get_geometry_dxwuimin2d
   public :: mdu_get_geometry_bedlevtype, mdu_get_geometry_kmx, mdu_get_geometry_stretchcoef
   public :: mdu_get_time_refdate

   public :: mdu_set_general_program, mdu_set_general_filetype, mdu_set_general_pathsrelativetoparent
   public :: mdu_set_geometry_netfile, mdu_set_geometry_drypointsfile, mdu_set_geometry_dxwuimin2d
   public :: mdu_set_geometry_bedlevtype, mdu_set_geometry_kmx, mdu_set_geometry_stretchcoef
   public :: mdu_set_time_refdate

contains

   function mdu_get_general_program(model) result(value)
      class(MduModel), intent(in) :: model
      character(len=:), allocatable :: value

      call model%get_string("general.program", value)
   end function mdu_get_general_program

   function mdu_get_general_filetype(model) result(value)
      class(MduModel), intent(in) :: model
      character(len=:), allocatable :: value

      call model%get_string_enum("general.fileType", value)
   end function mdu_get_general_filetype

   function mdu_get_general_pathsrelativetoparent(model) result(value)
      class(MduModel), intent(in) :: model
      logical :: value

      call model%get_bool("general.pathsRelativeToParent", value)
   end function mdu_get_general_pathsrelativetoparent

   function mdu_get_geometry_netfile(model) result(value)
      class(MduModel), intent(in) :: model
      character(len=:), allocatable :: value

      call model%get_path("geometry.netFile", value)
   end function mdu_get_geometry_netfile

   function mdu_get_geometry_drypointsfile(model) result(values)
      class(MduModel), intent(in) :: model
      character(len=:), dimension(:), allocatable :: values

      call model%get_path_list("geometry.dryPointsFile", values)
   end function mdu_get_geometry_drypointsfile

   function mdu_get_geometry_dxwuimin2d(model) result(value)
      class(MduModel), intent(in) :: model
      real(kind=real64) :: value

      call model%get_double("geometry.dxWuiMin2D", value)
   end function mdu_get_geometry_dxwuimin2d

   function mdu_get_geometry_bedlevtype(model) result(value)
      class(MduModel), intent(in) :: model
      integer :: value

      call model%get_int_enum("geometry.bedLevType", value)
   end function mdu_get_geometry_bedlevtype

   function mdu_get_geometry_kmx(model) result(value)
      class(MduModel), intent(in) :: model
      integer :: value

      call model%get_int("geometry.kmx", value)
   end function mdu_get_geometry_kmx

   function mdu_get_geometry_stretchcoef(model) result(values)
      class(MduModel), intent(in) :: model
      real(kind=real64), dimension(:), allocatable :: values

      call model%get_double_list("geometry.stretchCoef", values)
   end function mdu_get_geometry_stretchcoef

   function mdu_get_time_refdate(model, has_value) result(epoch)
      class(MduModel), intent(in) :: model
      logical, intent(out) :: has_value
      integer(kind=int64) :: epoch

      call model%get_datetime("time.refDate", epoch, has_value)
   end function mdu_get_time_refdate

   subroutine mdu_set_general_program(model, value)
      class(MduModel), intent(in) :: model
      character(len=*), intent(in) :: value

      call model%set_string("general.program", value)
   end subroutine mdu_set_general_program

   subroutine mdu_set_general_filetype(model, value)
      class(MduModel), intent(in) :: model
      character(len=*), intent(in) :: value

      call model%set_string_enum("general.fileType", value)
   end subroutine mdu_set_general_filetype

   subroutine mdu_set_general_pathsrelativetoparent(model, value)
      class(MduModel), intent(in) :: model
      logical, intent(in) :: value

      call model%set_bool("general.pathsRelativeToParent", value)
   end subroutine mdu_set_general_pathsrelativetoparent

   subroutine mdu_set_geometry_netfile(model, value)
      class(MduModel), intent(in) :: model
      character(len=*), intent(in) :: value

      call model%set_path("geometry.netFile", value)
   end subroutine mdu_set_geometry_netfile

   subroutine mdu_set_geometry_drypointsfile(model, values)
      class(MduModel), intent(in) :: model
      character(len=*), dimension(:), intent(in) :: values

      call model%set_path_list("geometry.dryPointsFile", values)
   end subroutine mdu_set_geometry_drypointsfile

   subroutine mdu_set_geometry_dxwuimin2d(model, value)
      class(MduModel), intent(in) :: model
      real(kind=real64), intent(in) :: value

      call model%set_double("geometry.dxWuiMin2D", value)
   end subroutine mdu_set_geometry_dxwuimin2d

   subroutine mdu_set_geometry_bedlevtype(model, value)
      class(MduModel), intent(in) :: model
      integer, intent(in) :: value

      call model%set_int_enum("geometry.bedLevType", value)
   end subroutine mdu_set_geometry_bedlevtype

   subroutine mdu_set_geometry_kmx(model, value)
      class(MduModel), intent(in) :: model
      integer, intent(in) :: value

      call model%set_int("geometry.kmx", value)
   end subroutine mdu_set_geometry_kmx

   subroutine mdu_set_geometry_stretchcoef(model, values)
      class(MduModel), intent(in) :: model
      real(kind=real64), dimension(:), intent(in) :: values

      call model%set_double_list("geometry.stretchCoef", values)
   end subroutine mdu_set_geometry_stretchcoef

   subroutine mdu_set_time_refdate(model, epoch, has_value)
      class(MduModel), intent(in) :: model
      integer(kind=int64), intent(in) :: epoch
      logical, intent(in) :: has_value

      call model%set_datetime("time.refDate", epoch, has_value)
   end subroutine mdu_set_time_refdate

end module dflowfm_io_generated
