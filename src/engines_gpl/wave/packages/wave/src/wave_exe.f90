program waves_main
!----- GPL ---------------------------------------------------------------------
!                                                                               
!  Copyright (C)  Stichting Deltares, 2011-2026.                                
!                                                                               
!  This program is free software: you can redistribute it and/or modify         
!  it under the terms of the GNU General Public License as published by         
!  the Free Software Foundation version 3.                                      
!                                                                               
!  This program is distributed in the hope that it will be useful,              
!  but WITHOUT ANY WARRANTY; without even the implied warranty of               
!  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the                
!  GNU General Public License for more details.                                 
!                                                                               
!  You should have received a copy of the GNU General Public License            
!  along with this program.  If not, see <http://www.gnu.org/licenses/>.        
!                                                                               
!  contact: delft3d.support@deltares.nl                                         
!  Stichting Deltares                                                           
!  P.O. Box 177                                                                 
!  2600 MH Delft, The Netherlands                                               
!                                                                               
!  All indications and logos of, and references to, "Delft3D" and "Deltares"    
!  are registered trademarks of Stichting Deltares, and remain the property of  
!  Stichting Deltares. All rights reserved.                                     
!                                                                               
!-------------------------------------------------------------------------------
!  
!  
!!--description-----------------------------------------------------------------
! NONE
!!--pseudo code and references--------------------------------------------------
! NONE
!!--declarations----------------------------------------------------------------
   use wave_main, only: wave_main_init, wave_main_step, wave_main_finish
   use wave_data, only: stand_alone, flow_online, flow_mud_online, &
       ONLINE_NONE, ONLINE_DELFTIO, ONLINE_DIMR, ONLINE_PRECICE, &
       COM_NONE, COM_NEFIS, COM_NETCDF
   use precision
   use wave_precice_adapter, only: export_capabilities
   use, intrinsic :: iso_fortran_env, only: error_unit
   !
   ! To raise floating-point invalid, divide-by-zero, and overflow exceptions:
   ! Activate the following line
   ! See also statements below
   !
   ! use ifcore
   ! 
   implicit none
!
! Global variables
!
!
! Local variables
!
   integer                                      :: arg
   integer                                      :: i
   integer                                      :: ierr
   integer                                      :: mode_in
   integer                                      :: online_in
   integer                                      :: com_file_type_in
   integer                                      :: mtdim
   integer                                      :: retval
   real(hp)                                     :: stepsize
   logical                                      :: mode_read
   logical                                      :: mdw_file_read
   logical                                      :: export_success
   character(256)                               :: tmpchar
   character(256)                               :: mdw_file     ! filename mdw file

   !
   ! To raise floating-point invalid, divide-by-zero, and overflow exceptions:
   ! Activate the following line
   ! See also statements below
   !
   ! INTEGER*4 OLD_FPE_FLAGS, NEW_FPE_FLAGS
!
!! executable statements -----------------------------------------------
!
   ! To raise floating-point invalid, divide-by-zero, and overflow exceptions:
   ! Activate the following two lines
   ! See also use statement above
   !
   ! NEW_FPE_FLAGS = FPE_M_TRAP_OVF + FPE_M_TRAP_DIV0 + FPE_M_TRAP_INV
   ! OLD_FPE_FLAGS = FOR_SET_FPE (NEW_FPE_FLAGS)
   !
   ! ====================================================================================
   ! INIT
   ! ====================================================================================
   !
   if (command_argument_count() > 0) then
       call get_command_argument(1, tmpchar)
       if (trim(tmpchar) == '--export-precice-capabilities') then
           if (command_argument_count() /= 2) then
               write(error_unit, '(a)') 'Usage: wave --export-precice-capabilities FILE.json'
               stop 1
           end if
           call get_command_argument(2, tmpchar, status=ierr)
           if (ierr /= 0) then
               write(error_unit, '(a)') 'Output filename is too long or could not be read.'
               stop 1
           end if
           call export_capabilities(trim(tmpchar), export_success)
           if (.not. export_success) then
               stop 1
           end if
           stop
       end if
   end if

   mode_in = stand_alone
   online_in = ONLINE_NONE
   com_file_type_in = COM_NONE
   select case(COMMAND_ARGUMENT_COUNT())
   case (1)
       call getarg(1,mdw_file)
   case (2)
       mode_read     = .false.
       mdw_file_read = .false.
       do arg=1,2
           call getarg(arg,tmpchar)
           tmpchar = trim(tmpchar)
           if (.not. mode_read) then
               if (tmpchar(1:9) == '--online=') then
                   select case (tmpchar(10:))
                   case ('none')
                       mode_in   = stand_alone
                       online_in = ONLINE_NONE
                       com_file_type_in = COM_NONE
                   case ('delftio')
                       mode_in   = flow_online
                       online_in = ONLINE_DELFTIO
                       com_file_type_in = COM_NEFIS
                   case ('dimr')
                       mode_in   = flow_online
                       online_in = ONLINE_DIMR
                       com_file_type_in = COM_NETCDF
                   case ('precice')
                       online_in = ONLINE_PRECICE
                       com_file_type_in = COM_NONE
                   case default
                       call wavestop(1, "Invalid command line argument: " // trim(tmpchar))
                   end select
                   mode_read = .true.
               else
                   read(tmpchar,*,iostat=ierr) mode_in
                   if (ierr /= 0) then
                       mdw_file = trim(tmpchar)
                       mdw_file_read = .true.
                   else
                       select case (mode_in)
                       case (stand_alone)
                           online_in = ONLINE_NONE
                           com_file_type_in = COM_NONE
                       case (flow_online, flow_mud_online)
                           online_in = ONLINE_DELFTIO
                           com_file_type_in = COM_NEFIS
                       case default
                           call wavestop(1, "Invalid command line argument: " // trim(tmpchar))
                       end select
                       mode_read = .true.
                   end if
               end if
           else
               if (mdw_file_read) then
                   call wavestop(1, "Invalid command line argument: either '" // trim(tmpchar) // "' or '" // trim(mdw_file) // "' must be a mode specification")
               end if
               mdw_file = tmpchar
           end if
       end do
   case default
      call usage()
      call wavestop(1, "Wrong number of command line arguments")
   endselect
   call small(mdw_file,len(mdw_file))

   do i=1,len(mdw_file)
      if (ichar(mdw_file(i:i)) == 0) mdw_file(i:i) = ' '
   enddo
   !
   retval = wave_main_init(mode_in, online_in, com_file_type_in, mdw_file)
   !
   ! ====================================================================================
   ! RUN
   ! ====================================================================================
   !
   stepsize = -1.0_hp
   retval = wave_main_step(stepsize)
   !
   ! ====================================================================================
   ! FINALIZE
   ! ====================================================================================
   !
   retval = wave_main_finish()
end program waves_main
