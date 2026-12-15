module m_netcdf_helpers
   use m_file_helpers, only: create_file
   use m_message_helpers, only: t_abort_threshold_guard
   implicit none(type, external)
   private
   public create_netcdf_from_cdl

   character(len=*), parameter :: NC_EXTENSION = ".nc"
contains

   !> Write a CDL fixture and convert it to NetCDF using ncgen from PATH.
   !! The `.nc` extension of the input filename is replaced with `.cdl` for the CDL file.
   !! Only a plain filename (ASCII letters, digits, underscores, hyphens and dots) is allowed: no directories.
   subroutine create_netcdf_from_cdl(nc_file, lines, success)
      use messagehandling, only: mess, LEVEL_ERROR, LEVEL_FATAL

      character(len=*), intent(in) :: nc_file !< Name of the netcdf file to generate. Must end in '.nc'
      character(len=*), dimension(:), intent(in) :: lines !< CDL file contents.
      logical, optional, intent(out) :: success !< Whether ncgen completed successfully.

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=:), allocatable :: cdl_file
      character(len=512) :: command_message
      integer :: command_status, exit_status

      ! Report errors through MessageHandling, but let the caller decide what to do with `success`.
      call abort_threshold%set(LEVEL_FATAL)
      if (present(success)) then
         success = .false.
      end if
      if (.not. is_plain_netcdf_filename(nc_file)) then
         call mess(LEVEL_ERROR, "Expected a NetCDF fixture filename with a basename and the extension .nc, containing only "// &
                   "letters, digits, '_', '-' and '.': "//trim(nc_file))
         return
      end if
      cdl_file = nc_file(1:len_trim(nc_file) - len(NC_EXTENSION))//".cdl"

      command_message = ""
      call create_file(cdl_file, lines)
      call execute_command_line( &
         'ncgen -o "'//trim(nc_file)//'" "'//cdl_file//'"', &
         cmdstat=command_status, cmdmsg=command_message, exitstat=exit_status)
      if (command_status /= 0) then
         call mess(LEVEL_ERROR, "Could not run ncgen for "//trim(nc_file)//": "//trim(command_message)// &
                   " cmdstat =", command_status)
         return
      end if
      if (exit_status /= 0) then
         call mess(LEVEL_ERROR, "ncgen failed for "//trim(nc_file)//" with exit status", exit_status)
         return
      end if
      if (present(success)) then
         success = .true.
      end if
   end subroutine create_netcdf_from_cdl

   !> Only allow a plain filename with a basename and the `.nc` extension, because `nc_file` ends up in a shell command.
   !! Path separators and drive colons are excluded on purpose, so fixtures can only be written to the working directory.
   pure logical function is_plain_netcdf_filename(nc_file) result(is_plain)
      character(len=*), intent(in) :: nc_file !< Filename to validate.
      character(len=*), parameter :: ALLOWED_CHARACTERS = &
         "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-."
      integer :: name_length

      is_plain = .false.
      name_length = len_trim(nc_file)
      if (name_length <= len(NC_EXTENSION)) then
         return
      end if
      if (verify(nc_file(1:name_length), ALLOWED_CHARACTERS) /= 0) then
         return
      end if
      is_plain = nc_file(name_length - len(NC_EXTENSION) + 1:name_length) == NC_EXTENSION
   end function is_plain_netcdf_filename

end module m_netcdf_helpers
