module test_dflowfm_io_string_helpers
   use, intrinsic :: iso_c_binding, only: c_ptr, c_char, c_int64_t, c_null_char, c_null_ptr, c_loc
   use assertions_gtest
   use dflowfm_io_string_helpers, only: f_to_c_string_array, c_string_to_f, c_string_array_to_f

   implicit none(type, external)

contains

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
   ! f_to_c_string_array
   !---------------------------------------------------------------------------
   !$gtest
   subroutine test_f_to_c_string_array_trims_trailing_blanks() bind(C)
      character(len=:, kind=c_char), allocatable, target :: buffer
      type(c_ptr), dimension(:), allocatable :: ptrs

      call f_to_c_string_array(["First ", "Second"], buffer, ptrs)

      if (.not. f90_assert_eq(size(ptrs), 2)) then
         return
      end if
      call f90_expect_eq(len(c_string_to_f(ptrs(1))), 5)
      call f90_expect_streq(c_string_to_f(ptrs(1)), "First")
      call f90_expect_streq(c_string_to_f(ptrs(2)), "Second")
   end subroutine test_f_to_c_string_array_trims_trailing_blanks

   !$gtest
   subroutine test_f_to_c_string_array_keeps_leading_blanks() bind(C)
      character(len=:, kind=c_char), allocatable, target :: buffer
      type(c_ptr), dimension(:), allocatable :: ptrs

      call f_to_c_string_array(["  lead", "x     "], buffer, ptrs)

      if (.not. f90_assert_eq(size(ptrs), 2)) then
         return
      end if
      call f90_expect_streq(c_string_to_f(ptrs(1)), "  lead")
      call f90_expect_streq(c_string_to_f(ptrs(2)), "x")
   end subroutine test_f_to_c_string_array_keeps_leading_blanks

   !$gtest
   subroutine test_f_to_c_string_array_blank_value_gives_empty_string() bind(C)
      character(len=:, kind=c_char), allocatable, target :: buffer
      type(c_ptr), dimension(:), allocatable :: ptrs

      call f_to_c_string_array(["   ", "a  ", "   "], buffer, ptrs)

      if (.not. f90_assert_eq(size(ptrs), 3)) then
         return
      end if
      call f90_expect_eq(len(c_string_to_f(ptrs(1))), 0)
      call f90_expect_streq(c_string_to_f(ptrs(2)), "a")
      call f90_expect_eq(len(c_string_to_f(ptrs(3))), 0)
   end subroutine test_f_to_c_string_array_blank_value_gives_empty_string

   !$gtest
   subroutine test_f_to_c_string_array_empty_list() bind(C)
      character(len=8), dimension(0) :: no_values
      character(len=:, kind=c_char), allocatable, target :: buffer
      type(c_ptr), dimension(:), allocatable :: ptrs

      call f_to_c_string_array(no_values, buffer, ptrs)

      call f90_expect_eq(size(ptrs), 0)
   end subroutine test_f_to_c_string_array_empty_list

   !$gtest
   subroutine test_f_to_c_string_array_round_trip() bind(C)
      character(len=:, kind=c_char), allocatable, target :: buffer
      type(c_ptr), dimension(:), allocatable, target :: ptrs
      character(len=:), dimension(:), allocatable :: values

      call f_to_c_string_array(["alpha", "b    "], buffer, ptrs)

      values = c_string_array_to_f(c_loc(ptrs), size(ptrs, kind=c_int64_t))

      if (.not. f90_assert_eq(size(values), 2)) then
         return
      end if
      call f90_expect_eq(len(values), 5)
      call f90_expect_streq(values(1), "alpha")
      call f90_expect_streq(values(2), "b    ")
   end subroutine test_f_to_c_string_array_round_trip

end module test_dflowfm_io_string_helpers
