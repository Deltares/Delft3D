module test_dflowfm_io_string_helpers
   use, intrinsic :: iso_c_binding, only: c_ptr, c_char, c_int32_t, c_int64_t, c_null_char, c_null_ptr, &
                                          c_loc, c_associated
   use assertions_gtest
   use dflowfm_io_string_helpers, only: set_c_string_list, c_string_to_f, c_string_array_to_f

   implicit none(type, external)

   integer, parameter :: CAPTURE_LENGTH = 64
   integer(c_int32_t), parameter :: FAKE_SETTER_RESULT = 42

   ! State recorded by fake_string_list_setter.
   type(c_ptr) :: captured_handle = c_null_ptr
   character(len=:), allocatable :: captured_key
   integer :: captured_size = -1
   character(len=CAPTURE_LENGTH), dimension(:), allocatable :: captured_values
   integer, dimension(:), allocatable :: captured_lengths

contains

   !> Stand-in for a C list setter that records what it receives.
   function fake_string_list_setter(handle, key, list, n_values) result(res) bind(C)
      type(c_ptr), value, intent(in) :: handle
      character(kind=c_char), dimension(*), intent(in) :: key
      type(c_ptr), dimension(*), intent(in) :: list
      integer(c_int64_t), value, intent(in) :: n_values

      integer(c_int32_t) :: res
      character(len=:), allocatable :: value
      integer :: i

      call reset_capture()
      captured_handle = handle
      i = 1
      do while (key(i) /= c_null_char)
         captured_key = captured_key//key(i)
         i = i + 1
      end do
      captured_size = int(n_values)
      allocate (captured_values(captured_size), captured_lengths(captured_size))
      do i = 1, captured_size
         value = c_string_to_f(list(i))
         captured_values(i) = value
         captured_lengths(i) = len(value)
      end do
      res = FAKE_SETTER_RESULT
   end function fake_string_list_setter

   subroutine reset_capture()
      captured_handle = c_null_ptr
      captured_key = ''
      captured_size = -1
      if (allocated(captured_values)) then
         deallocate (captured_values)
      end if
      if (allocated(captured_lengths)) then
         deallocate (captured_lengths)
      end if
   end subroutine reset_capture

   !---------------------------------------------------------------------------
   ! c_string_to_f
   !---------------------------------------------------------------------------
   !$gtest
   subroutine test_c_string_to_f_null_gives_empty_string() bind(C)
      character(len=:), allocatable :: str

      str = c_string_to_f(c_null_ptr)

      call f90_expect_eq(len(str), 0)
   end subroutine test_c_string_to_f_null_gives_empty_string

   !$gtest
   subroutine test_c_string_to_f_copies_contents() bind(C)
      character(len=:, kind=c_char), allocatable, target :: cstr
      character(len=:), allocatable :: str

      cstr = "hello world"//c_null_char

      str = c_string_to_f(c_loc(cstr(1:1)))

      call f90_expect_eq(len(str), 11)
      call f90_expect_streq(str, "hello world")
   end subroutine test_c_string_to_f_copies_contents

   !$gtest
   subroutine test_c_string_to_f_empty_c_string() bind(C)
      character(len=:, kind=c_char), allocatable, target :: cstr
      character(len=:), allocatable :: str

      cstr = c_null_char

      str = c_string_to_f(c_loc(cstr(1:1)))

      call f90_expect_eq(len(str), 0)
   end subroutine test_c_string_to_f_empty_c_string

   !$gtest
   subroutine test_c_string_to_f_keeps_leading_and_trailing_blanks() bind(C)
      character(len=:, kind=c_char), allocatable, target :: cstr
      character(len=:), allocatable :: str

      cstr = "  padded  "//c_null_char

      str = c_string_to_f(c_loc(cstr(1:1)))

      call f90_expect_eq(len(str), 10)
      call f90_expect_streq(str, "  padded  ")
   end subroutine test_c_string_to_f_keeps_leading_and_trailing_blanks

   !$gtest
   subroutine test_c_string_to_f_stops_at_first_null() bind(C)
      character(len=:, kind=c_char), allocatable, target :: cstr
      character(len=:), allocatable :: str

      cstr = "first"//c_null_char//"second"//c_null_char

      str = c_string_to_f(c_loc(cstr(1:1)))

      call f90_expect_streq(str, "first")
   end subroutine test_c_string_to_f_stops_at_first_null

   !$gtest
   subroutine test_c_string_to_f_returns_independent_copy() bind(C)
      character(len=:, kind=c_char), allocatable, target :: cstr
      character(len=:), allocatable :: str

      cstr = "original"//c_null_char

      str = c_string_to_f(c_loc(cstr(1:1)))
      cstr(1:8) = "modified"

      call f90_expect_streq(str, "original")
   end subroutine test_c_string_to_f_returns_independent_copy

   !---------------------------------------------------------------------------
   ! c_string_array_to_f
   !---------------------------------------------------------------------------
   !$gtest
   subroutine test_c_string_array_to_f_null_gives_empty_array() bind(C)
      character(len=:), dimension(:), allocatable :: values

      values = c_string_array_to_f(c_null_ptr, 3_c_int64_t)

      call f90_expect_eq(size(values), 0)
      call f90_expect_eq(len(values), 0)
   end subroutine test_c_string_array_to_f_null_gives_empty_array

   !$gtest
   subroutine test_c_string_array_to_f_non_positive_count_gives_empty_array() bind(C)
      character(len=:, kind=c_char), allocatable, target :: chars
      type(c_ptr), dimension(1), target :: cstrs
      character(len=:), dimension(:), allocatable :: values

      chars = "a"//c_null_char
      cstrs = [c_loc(chars(1:1))]

      values = c_string_array_to_f(c_loc(cstrs), 0_c_int64_t)
      call f90_expect_eq(size(values), 0)

      values = c_string_array_to_f(c_loc(cstrs), -1_c_int64_t)
      call f90_expect_eq(size(values), 0)
   end subroutine test_c_string_array_to_f_non_positive_count_gives_empty_array

   !$gtest
   subroutine test_c_string_array_to_f_pads_to_longest_string() bind(C)
      character(len=:, kind=c_char), allocatable, target :: chars
      type(c_ptr), dimension(3), target :: cstrs
      character(len=:), dimension(:), allocatable :: values

      ! "a", "bcd" and "" packed back to back.
      chars = "a"//c_null_char//"bcd"//c_null_char//c_null_char
      cstrs = [c_loc(chars(1:1)), c_loc(chars(3:3)), c_loc(chars(7:7))]

      values = c_string_array_to_f(c_loc(cstrs), 3_c_int64_t)

      if (.not. f90_assert_eq(size(values), 3)) then
         return
      end if
      call f90_expect_eq(len(values), 3)
      call f90_expect_streq(values(1), "a  ")
      call f90_expect_streq(values(2), "bcd")
      call f90_expect_streq(values(3), "   ")
   end subroutine test_c_string_array_to_f_pads_to_longest_string

   !$gtest
   subroutine test_c_string_array_to_f_null_element_gives_blank_entry() bind(C)
      character(len=:, kind=c_char), allocatable, target :: chars
      type(c_ptr), dimension(2), target :: cstrs
      character(len=:), dimension(:), allocatable :: values

      chars = "ab"//c_null_char
      cstrs = [c_null_ptr, c_loc(chars(1:1))]

      values = c_string_array_to_f(c_loc(cstrs), 2_c_int64_t)

      if (.not. f90_assert_eq(size(values), 2)) then
         return
      end if
      call f90_expect_eq(len(values), 2)
      call f90_expect_streq(values(1), "  ")
      call f90_expect_streq(values(2), "ab")
   end subroutine test_c_string_array_to_f_null_element_gives_blank_entry

   !$gtest
   subroutine test_c_string_array_to_f_reads_only_requested_count() bind(C)
      character(len=:, kind=c_char), allocatable, target :: chars
      type(c_ptr), dimension(3), target :: cstrs
      character(len=:), dimension(:), allocatable :: values

      chars = "a"//c_null_char//"b"//c_null_char//"longest"//c_null_char
      cstrs = [c_loc(chars(1:1)), c_loc(chars(3:3)), c_loc(chars(5:5))]

      values = c_string_array_to_f(c_loc(cstrs), 2_c_int64_t)

      if (.not. f90_assert_eq(size(values), 2)) then
         return
      end if
      call f90_expect_eq(len(values), 1)
      call f90_expect_streq(values(1), "a")
      call f90_expect_streq(values(2), "b")
   end subroutine test_c_string_array_to_f_reads_only_requested_count

   !---------------------------------------------------------------------------
   ! set_c_string_list
   !---------------------------------------------------------------------------
   !$gtest
   subroutine test_set_c_string_list_passes_trimmed_key_and_values() bind(C)
      integer :: res

      call reset_capture()

      res = set_c_string_list(fake_string_list_setter, c_null_ptr, "general.files  ", ["First ", "Second"])

      call f90_expect_eq(res, int(FAKE_SETTER_RESULT))
      call f90_expect_streq(captured_key, "general.files")
      if (.not. f90_assert_eq(captured_size, 2)) then
         return
      end if
      call f90_expect_eq(captured_lengths(1), 5)
      call f90_expect_eq(captured_lengths(2), 6)
      call f90_expect_streq(trim(captured_values(1)), "First")
      call f90_expect_streq(trim(captured_values(2)), "Second")
   end subroutine test_set_c_string_list_passes_trimmed_key_and_values

   !$gtest
   subroutine test_set_c_string_list_keeps_leading_blanks() bind(C)
      integer :: res

      call reset_capture()

      res = set_c_string_list(fake_string_list_setter, c_null_ptr, "key", ["  lead", "x     "])

      if (.not. f90_assert_eq(captured_size, 2)) then
         return
      end if
      call f90_expect_eq(captured_lengths(1), 6)
      call f90_expect_eq(captured_lengths(2), 1)
      call f90_expect_streq(captured_values(1)(1:6), "  lead")
   end subroutine test_set_c_string_list_keeps_leading_blanks

   !$gtest
   subroutine test_set_c_string_list_blank_value_gives_empty_string() bind(C)
      integer :: res

      call reset_capture()

      res = set_c_string_list(fake_string_list_setter, c_null_ptr, "key", ["   ", "a  ", "   "])

      if (.not. f90_assert_eq(captured_size, 3)) then
         return
      end if
      call f90_expect_eq(captured_lengths(1), 0)
      call f90_expect_eq(captured_lengths(2), 1)
      call f90_expect_eq(captured_lengths(3), 0)
   end subroutine test_set_c_string_list_blank_value_gives_empty_string

   !$gtest
   subroutine test_set_c_string_list_empty_list() bind(C)
      character(len=8), dimension(0) :: no_values
      integer :: res

      call reset_capture()

      res = set_c_string_list(fake_string_list_setter, c_null_ptr, "key", no_values)

      call f90_expect_eq(res, int(FAKE_SETTER_RESULT))
      call f90_expect_eq(captured_size, 0)
   end subroutine test_set_c_string_list_empty_list

   !$gtest
   subroutine test_set_c_string_list_passes_handle_through() bind(C)
      integer, target :: dummy_object
      integer :: res

      call reset_capture()

      res = set_c_string_list(fake_string_list_setter, c_loc(dummy_object), "key", ["value"])

      call f90_expect_true(c_associated(captured_handle, c_loc(dummy_object)))
   end subroutine test_set_c_string_list_passes_handle_through

end module test_dflowfm_io_string_helpers
