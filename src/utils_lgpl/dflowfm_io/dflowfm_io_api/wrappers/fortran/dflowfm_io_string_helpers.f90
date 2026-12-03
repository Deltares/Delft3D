!> String and list-of-strings marshalling helpers for the Fortran wrapper.
module dflowfm_io_string_helpers
   use, intrinsic :: iso_c_binding, only: c_ptr, c_char, c_size_t, c_int64_t, &
                                          c_associated, c_loc, c_f_pointer, c_f_strpointer, f_c_string
   implicit none(type, external)
   private

   public :: f_to_c_string_array, c_string_to_f, c_string_array_to_f

   interface
      !> Use the C strlen function to get the length of a null-terminated string.
      function c_strlen(str) result(length) bind(C, name="strlen")
         import :: c_ptr, c_size_t
         type(c_ptr), value, intent(in) :: str
         integer(c_size_t) :: length
      end function
   end interface

contains

   !> Convert a Fortran list of strings (trailing blanks trimmed) into null-terminated C strings.
   !! ptrs points into buffer, so the actual buffer argument must have the TARGET attribute
   !! and stay alive while ptrs is in use.
   subroutine f_to_c_string_array(values, buffer, ptrs)
      character(len=*), dimension(:), intent(in) :: values !< Strings to convert.
      character(len=:, kind=c_char), allocatable, target, intent(out) :: buffer !< Storage for the C strings.
      type(c_ptr), dimension(:), allocatable, intent(out) :: ptrs !< Pointer to each C string in buffer.

      integer :: i, first, last

      ! All strings are packed back to back, each followed by its null terminator.
      allocate (character(len=sum(len_trim(values)) + size(values), kind=c_char) :: buffer)
      allocate (ptrs(size(values)))
      first = 1
      do i = 1, size(values)
         last = first + len_trim(values(i))
         buffer(first:last) = f_c_string(values(i))
         ptrs(i) = c_loc(buffer(first:first))
         first = last + 1
      end do
   end subroutine

   !> Copy the contents of a null-terminated C string into a Fortran string; null yields ''.
   function c_string_to_f(cstr) result(str)
      type(c_ptr), intent(in) :: cstr !< C string pointer.

      character(len=:), allocatable :: str
      character(len=:, kind=c_char), pointer :: fstr

      if (c_associated(cstr)) then
         call c_f_strpointer(cstr, fstr, c_strlen(cstr))
         str = fstr
      else
         str = ''
      end if
   end function

   !> Copy the contents of a C array of null-terminated strings into a Fortran string array,
   !! padded to the length of the longest string.
   function c_string_array_to_f(cstr_array, n) result(values)
      type(c_ptr), intent(in) :: cstr_array !< C string-pointer array, or null for an empty list.
      integer(c_int64_t), intent(in) :: n !< Number of strings in the array.

      character(len=:), dimension(:), allocatable :: values
      type(c_ptr), dimension(:), pointer :: cstrs
      integer(c_size_t) :: max_len
      integer :: i

      if (.not. c_associated(cstr_array) .or. n <= 0) then
         allocate (character(len=0) :: values(0))
         return
      end if

      call c_f_pointer(cstr_array, cstrs, [n])
      max_len = 0
      do i = 1, size(cstrs)
         if (c_associated(cstrs(i))) then
            max_len = max(max_len, c_strlen(cstrs(i)))
         end if
      end do

      allocate (character(len=max_len) :: values(size(cstrs)))
      do i = 1, size(cstrs)
         values(i) = c_string_to_f(cstrs(i))
      end do
   end function

end module dflowfm_io_string_helpers
