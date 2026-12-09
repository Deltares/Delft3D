module test_dflowfm_io_core
   use, intrinsic :: iso_c_binding, only: c_null_char
   use, intrinsic :: iso_fortran_env, only: int64, real64
   use assertions_gtest
   use m_dflowfm_io
   use m_dflowfm_io_core, only: mdu_get_int_core, mdu_get_bool_core, mdu_get_double_core, &
                             mdu_get_string_core, mdu_get_path_core, mdu_get_datetime_core, &
                             mdu_get_int_enum_core, mdu_get_string_enum_core, &
                             mdu_get_string_list_core, mdu_get_path_list_core, mdu_get_double_list_core, &
                             mdu_set_int_core, mdu_set_bool_core, mdu_set_double_core, &
                             mdu_set_string_core, mdu_set_path_core, mdu_set_datetime_core, &
                             mdu_set_int_enum_core, mdu_set_string_enum_core, &
                             mdu_set_string_list_core, mdu_set_path_list_core, mdu_set_double_list_core

   implicit none

   integer :: reported_errors = 0

   ! Minimal MDU content used by the round-trip tests.
   character(len=*), parameter :: MINIMAL_MDU = &
                                  "[general]"//char(10)// &
                                  "fileType    = modelDef"//char(10)// &
                                  "fileVersion = 1.09"//char(10)// &
                                  ""//char(10)// &
                                  "[geometry]"//char(10)// &
                                  "NetFile     = simplechannel_net.nc"//char(10)// &
                                  "DryPointsFile = dry.pol dry.xyz"

contains

   subroutine terminate_on_error(message)
      character(len=*), intent(in) :: message
      error stop 'FATAL ERROR IN TEST, ABORTING: '//trim(message)
   end subroutine terminate_on_error

   subroutine ignore_error(message)
      character(len=*), intent(in) :: message
      reported_errors = reported_errors + 1
      print *, "Ignoring error in test: ", trim(message)
   end subroutine ignore_error

   !$gtest
   subroutine test_create_and_destroy() bind(C)
      type(MduModel) :: model
      logical :: success = .false.

      call f90_expect_eq(model%has_valid_handle(), .false.)
      call model%create(success, terminate_on_error)
      call f90_expect_eq(success, .true.)
      call f90_expect_eq(model%has_valid_handle(), .true.)

      ! Call finalizer manually
      call model%destroy(success, terminate_on_error)
      call f90_expect_eq(success, .true.)
      call f90_expect_eq(model%has_valid_handle(), .false.)
   end subroutine test_create_and_destroy

   !$gtest
   subroutine test_create_and_go_out_of_scope() bind(C)
      type(MduModel) :: model
      logical :: success = .false.

      call f90_expect_eq(model%has_valid_handle(), .false.)
      call model%create(success, terminate_on_error)
      call f90_expect_eq(success, .true.)
      call f90_expect_eq(model%has_valid_handle(), .true.)

      ! Object goes out of scope, finalizer should be called automatically
   end subroutine test_create_and_go_out_of_scope

   !$gtest
   subroutine test_load_from_string() bind(C)
      type(MduModel) :: model
      integer :: value
      logical :: success = .false.

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_get_int_core(model, "geometry.kmx", value)
      call f90_expect_eq(value, 0)
   end subroutine test_load_from_string

   !$gtest
   subroutine test_save_and_load_from_file() bind(C)
      character(len=*), parameter :: filename = "test_dflowfm_io_roundtrip.mdu"
      type(MduModel) :: source_model
      type(MduModel) :: loaded_model
      character(len=:), allocatable :: value
      logical :: success = .false.
      integer :: unit
      integer :: io_status

      call source_model%create(success, terminate_on_error)
      call source_model%load_from_string(MINIMAL_MDU, success, terminate_on_error)
      call mdu_set_string_core(source_model, "general.program", "File round trip")
      call source_model%save_to_file(filename, success, terminate_on_error)
      call f90_expect_eq(success, .true.)

      call loaded_model%create(success, terminate_on_error)
      call loaded_model%load_from_file(filename, success, terminate_on_error)
      call f90_expect_eq(success, .true.)
      call mdu_get_string_core(loaded_model, "general.program", value)
      call f90_expect_streq(trim(value)//c_null_char, "File round trip"//c_null_char)

      open (newunit=unit, file=filename, status="old", iostat=io_status)
      call f90_expect_eq(io_status, 0)
      if (io_status == 0) close (unit, status="delete")
   end subroutine test_save_and_load_from_file

   !$gtest
   subroutine test_set_and_get_int() bind(C)
      type(MduModel) :: model
      integer :: value
      logical :: success = .false.

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_int_core(model, "geometry.kmx", 5)
      call mdu_get_int_core(model, "geometry.kmx", value)
      call f90_expect_eq(value, 5)
   end subroutine test_set_and_get_int

   !$gtest
   subroutine test_set_and_get_bool() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      logical :: value

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_bool_core(model, "geometry.usecaching", .false.)
      call mdu_get_bool_core(model, "geometry.usecaching", value)
      call f90_expect_eq(value, .false.)
   end subroutine test_set_and_get_bool

   !$gtest
   subroutine test_set_and_get_double() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      real(kind=real64) :: value

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_double_core(model, "numerics.cflmax", 0.9_real64)
      call mdu_get_double_core(model, "numerics.cflmax", value)
      call f90_expect_near(value, 0.9_real64, 1.0e-10_real64)
   end subroutine test_set_and_get_double

   !$gtest
   subroutine test_set_and_get_string() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      character(len=:), allocatable :: value

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_string_core(model, "general.program", "My Program")
      call mdu_get_string_core(model, "general.program", value)
      call f90_expect_streq(trim(value)//c_null_char, "My Program"//c_null_char)
   end subroutine test_set_and_get_string

   !$gtest
   subroutine test_set_and_get_path() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      character(len=:), allocatable :: value

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_path_core(model, "geometry.netfile", "new_net.nc")
      call mdu_get_path_core(model, "geometry.netfile", value)
      call f90_expect_streq(trim(value)//c_null_char, "new_net.nc"//c_null_char)
   end subroutine test_set_and_get_path

   !$gtest
   subroutine test_set_and_get_int_enum() bind(C)
      type(MduModel) :: model
      integer :: value
      logical :: success = .false.

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_int_enum_core(model, "general.autostart", 1)
      call mdu_get_int_enum_core(model, "general.autostart", value)
      call f90_expect_eq(value, 1)
   end subroutine test_set_and_get_int_enum

   !$gtest
   subroutine test_set_and_get_string_enum() bind(C)
      type(MduModel) :: model
      character(len=:), allocatable :: value
      logical :: success = .false.

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_string_enum_core(model, "time.tunit", "M")
      call mdu_get_string_enum_core(model, "time.tunit", value)
      call f90_expect_streq(trim(value)//c_null_char, "M"//c_null_char)
   end subroutine test_set_and_get_string_enum

   !$gtest
   subroutine test_set_and_get_datetime() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      integer(kind=int64) :: epoch
      logical :: has_value

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_datetime_core(model, "time.refdate", 978307200_int64, .true.) ! 2001-01-01 UTC
      call mdu_get_datetime_core(model, "time.refdate", epoch, has_value)
      call f90_expect_eq(has_value, .true.)
      call f90_expect_eq(int(epoch), 978307200)
   end subroutine test_set_and_get_datetime

! The production MDU schema currently has no string-list property. Exercise
! both API functions with a known key of another type and verify their errors.
   !$gtest
   subroutine test_string_list_type_mismatch_fails() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      character(len=:), allocatable :: values(:)

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      reported_errors = 0
      call model%set_error_handler(ignore_error)
      call mdu_set_string_list_core(model, "general.program", ["First ", "Second"])
      call f90_expect_eq(reported_errors, 1)
      call mdu_get_string_list_core(model, "general.program", values)
      call f90_expect_eq(reported_errors, 2)
      call f90_expect_eq(allocated(values), .false.)
   end subroutine test_string_list_type_mismatch_fails

   !$gtest
   subroutine test_set_and_get_double_list() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      real(kind=real64), allocatable :: values(:)

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_double_list_core(model, "wind.cdbreakpoints", &
                                    [0.001_real64, 0.005_real64, 0.01_real64])
      call mdu_get_double_list_core(model, "wind.cdbreakpoints", values)
      call f90_expect_eq(size(values), 3)
      call f90_expect_near(values(1), 0.001_real64, 1.0e-10_real64)
      call f90_expect_near(values(2), 0.005_real64, 1.0e-10_real64)
      call f90_expect_near(values(3), 0.01_real64, 1.0e-10_real64)
   end subroutine test_set_and_get_double_list

   !$gtest
   subroutine test_get_path_list() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      character(len=:), allocatable :: values(:)

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call mdu_set_path_list_core(model, "geometry.drypointsfile", ["pt1.pol", "pt2.pol"])
      call mdu_get_path_list_core(model, "geometry.drypointsfile", values)
      call f90_expect_eq(size(values), 2)
      call f90_expect_streq(trim(values(1))//c_null_char, "pt1.pol"//c_null_char)
      call f90_expect_streq(trim(values(2))//c_null_char, "pt2.pol"//c_null_char)
   end subroutine test_get_path_list

   !$gtest
   subroutine test_save_to_string() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      character(len=:), allocatable :: text

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call model%save_to_string(text, success, terminate_on_error)
      call f90_expect_eq(success, .true.)
      call f90_expect_eq(len(text) > 0, .true.)
   end subroutine test_save_to_string

   !$gtest
   subroutine test_get_unknown_key_fails() bind(C)
      type(MduModel) :: model
      integer :: value
      logical :: success = .false.
      character(len=:), allocatable :: error

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      reported_errors = 0
      call model%set_error_handler(ignore_error)
      call mdu_get_int_core(model, "nonexisting.key", value)
      call f90_expect_eq(reported_errors, 1)
      call model%get_last_error(error)
      call f90_expect_eq(len(error) > 0, .true.)
   end subroutine test_get_unknown_key_fails

   !$gtest
   subroutine test_get_issues() bind(C)
      type(MduModel) :: model
      logical :: success = .false.
      type(MduIssue), allocatable :: issues(:)

      call model%create(success, terminate_on_error)
      call model%load_from_string(MINIMAL_MDU, success, terminate_on_error)

      call model%get_issues(issues, success, terminate_on_error)
      call f90_expect_eq(success, .true.)
      call f90_expect_eq(allocated(issues), .true.)
   end subroutine test_get_issues

end module test_dflowfm_io_core
