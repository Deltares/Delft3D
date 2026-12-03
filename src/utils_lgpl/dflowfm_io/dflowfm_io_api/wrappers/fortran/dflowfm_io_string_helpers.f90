!> String and list-of-strings marshalling helpers for the Fortran wrapper.
module dflowfm_io_string_helpers
   use, intrinsic :: iso_c_binding, only: c_ptr, c_char, c_size_t, c_int32_t, c_int64_t, &
                                          c_associated, c_loc, c_f_pointer, c_f_strpointer, f_c_string
   implicit none(type, external)
   private

   public :: set_c_string_list, c_string_to_f, c_string_array_to_f

   !> Interface shared by the C setters that take an array of null-terminated strings.
   abstract interface
      function c_string_list_setter_i(handle, key, list, size) result(res) bind(C)
         import :: c_ptr, c_char, c_int32_t, c_int64_t
         type(c_ptr), value, intent(in) :: handle !< Model handle.
         character(kind=c_char), dimension(*), intent(in) :: key !< Null-terminated dotted key.
         type(c_ptr), dimension(*), intent(in) :: list !< Array of null-terminated string pointers.
         integer(c_int64_t), value, intent(in) :: size !< Number of elements.
         integer(c_int32_t) :: res
      end function
   end interface

   interface
      !> Use the C strlen function to get the length of a null-terminated string.
      function c_strlen(str) result(length) bind(C, name="strlen")
         import :: c_ptr, c_size_t
         type(c_ptr), value, intent(in) :: str
         integer(c_size_t) :: length
      end function
   end interface

contains

   !> Pass a Fortran list of strings (trailing blanks trimmed) to a C list setter.
   function set_c_string_list(setter, handle, key, values) result(res)
      procedure(c_string_list_setter_i) :: setter !< C setter to call.
      type(c_ptr), intent(in) :: handle !< Model handle.
      character(len=*), intent(in) :: key !< Property key.
      character(len=*), dimension(:), intent(in) :: values !< Strings to pass.
      integer :: res
      
      character(len=:, kind=c_char), allocatable, target :: buffer
      type(c_ptr), dimension(size(values)) :: ptrs
      integer :: i, first, last

      ! All strings are packed back to back, each followed by its null terminator.
      allocate (character(len=sum(len_trim(values)) + size(values), kind=c_char) :: buffer)
      first = 1
      do i = 1, size(values)
         last = first + len_trim(values(i))
         buffer(first:last) = f_c_string(values(i))
         ptrs(i) = c_loc(buffer(first:first))
         first = last + 1
      end do

      res = int(setter(handle, f_c_string(key), ptrs, size(values, kind=c_int64_t)))
   end function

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
