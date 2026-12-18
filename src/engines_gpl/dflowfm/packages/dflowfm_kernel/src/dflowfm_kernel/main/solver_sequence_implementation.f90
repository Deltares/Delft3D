!----- AGPL --------------------------------------------------------------------
!
!  Copyright (C)  Stichting Deltares, 2017-2026.
!
!  This file is part of Delft3D (D-Flow Flexible Mesh component).
!
!  Delft3D is free software: you can redistribute it and/or modify
!  it under the terms of the GNU Affero General Public License as
!  published by the Free Software Foundation version 3.
!
!  Delft3D is distributed in the hope that it will be useful,
!  but WITHOUT ANY WARRANTY; without even the implied warranty of
!  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!  GNU Affero General Public License for more details.
!
!  You should have received a copy of the GNU Affero General Public License
!  along with Delft3D.  If not, see <http://www.gnu.org/licenses/>.
!
!  contact: delft3d.support@deltares.nl
!  Stichting Deltares
!  P.O. Box 177
!  2600 MH Delft, The Netherlands
!
!  All indications and logos of, and references to, "Delft3D",
!  "D-Flow Flexible Mesh" and "Deltares" are registered trademarks of Stichting
!  Deltares, and remain the property of Stichting Deltares. All rights reserved.
!
!-------------------------------------------------------------------------------

submodule(m_solver_sequence) solver_sequence_implementation
   use precision, only: dp, comparereal
   implicit none(type, external)
contains

   !> Read the sequence file selected by FLOW_SOLVER_SEQUENCE.
   module subroutine read_solver_sequence(filename, istat)
      use dfm_error, only: DFM_GENERICERROR, DFM_NOERR
      use m_flowparameters, only: solver_sequence, FLOW_SOLVER_FM, FLOW_SOLVER_FROZEN_1D2D
      use m_flow, only: kmx
      use m_flowtimes, only: tfac, dt_user, tstart_user
      use string_module, only: str_lower
      use tree_structures, only: tree_data, tree_count_nodes_byname, tree_num_nodes, tree_get_name
      use properties, only: tree_create, tree_destroy, prop_file, prop_get
      use messagehandling, only: mess, LEVEL_ERROR

      character(len=*), intent(in) :: filename !< Name of the sequence file.
      integer, intent(out) :: istat !< Error status, DFM_NOERR if successful.

      type(tree_data), pointer :: sequence_tree, block
      character(len=255) :: file_type, solver_name, block_name
      real(kind=dp) :: start_time, step_number
      real(kind=dp) :: version
      logical :: found, read_error
      integer :: i, period, readerr, nperiods
      character(len=32) :: period_number
      character(:), allocatable :: msg

      istat = DFM_GENERICERROR
      call tree_create(trim(filename), sequence_tree)
      call prop_file('ini', filename, sequence_tree, readerr)
      if (readerr /= 0) then
         call mess(LEVEL_ERROR, 'Cannot read solver sequence file: '//trim(filename))
         call tree_destroy(sequence_tree)
         return
      end if

      file_type = ' '
      version = -1.0_dp
      call prop_get(sequence_tree, 'General', 'fileType', file_type, found)
      call prop_get(sequence_tree, 'General', 'fileVersion', version, found)
      call str_lower(file_type)
      nperiods = tree_count_nodes_byname(sequence_tree, 'Period')
      if (trim(file_type) /= 'solversequence' .or. version /= 1.0_dp .or. &
          tree_count_nodes_byname(sequence_tree, 'General') /= 1 .or. nperiods < 1 .or. &
          tree_num_nodes(sequence_tree) /= nperiods + 1 .or. dt_user <= 0.0_dp) then
         call mess(LEVEL_ERROR, 'Invalid solver sequence General block, or no Period blocks: '//trim(filename))
         call tree_destroy(sequence_tree)
         return
      end if

      allocate (solver_sequence(nperiods))
      period = 0
      read_error = .true.
      msg = 'Unspecified error while reading solver sequence file.'
      do i = 1, tree_num_nodes(sequence_tree)
         block => sequence_tree%child_nodes(i)%node_ptr
         block_name = tree_get_name(block)
         call str_lower(block_name)
         if (trim(block_name) /= 'period') then
            cycle
         end if
         period = period + 1
         start_time = 0.0_dp
         call prop_get(block, 'tStart', start_time, found)
         if (.not. found) then
             msg = 'Missing tStart in solver sequence file.'
            exit
         end if
         solver_sequence(period)%tstart = start_time * tfac
         step_number = (solver_sequence(period)%tstart - tstart_user) / dt_user
         if (abs(step_number - anint(step_number)) > 1.0e-8_dp) then
             msg = 'Each tStart in the solver sequence file should be a multiple of dt_user.'
            exit
         end if
         if (period == 1) then
            ! start of first block must be equal or before the simulation start time
            if (comparereal(solver_sequence(period)%tstart, tstart_user) > 0) then
               msg = 'The tStart of first Period block should be smaller or equal to the simulation start time.'
               exit
            end if
         else
            if (solver_sequence(period)%tstart <= solver_sequence(period - 1)%tstart) then
               msg = 'The tStart times of the Period blocks should be in increasing order.'
               exit
            end if
         end if
         solver_name = 'frozen1d2d'
         call prop_get(block, 'flowSolver', solver_name)
         call str_lower(solver_name)
         select case (trim(solver_name))
         case ('generic1d2d3d')
            solver_sequence(period)%solver = FLOW_SOLVER_FM
         case ('frozen1d2d')
            solver_sequence(period)%solver = FLOW_SOLVER_FROZEN_1D2D
            if (kmx /= 0) then
               msg = 'Frozen 1D/2D flow is not supported for 3D models.'
               exit
            end if
         case default
            msg = 'Invalid flowSolver in Period block in solver sequence file.'
            exit
         end select
         call prop_get(block, 'restartFile', solver_sequence(period)%restart_file)
         call prop_get(block, 'restartDateTime', solver_sequence(period)%restart_date_time)
         call prop_get(block, 'useRestartBedlevel', solver_sequence(period)%use_restart_bedlevel)
         call prop_get(block, 'useRestartBedComp', solver_sequence(period)%use_restart_bedcomp)
         call prop_get(block, 'useRestartTimestep', solver_sequence(period)%use_restart_timestep)
         if (len_trim(solver_sequence(period)%restart_date_time) > 0 .and. &
             len_trim(solver_sequence(period)%restart_file) == 0) then
            msg = 'Missing restartFile or restartDateTime in Period block in solver sequence file.'
            exit
         end if
         if (period == nperiods) then
             read_error = .false.
         end if
      end do

      if (read_error) then
         write (period_number, '(i0)') period
         call mess(LEVEL_ERROR, 'Invalid Period block '//trim(period_number)//' in solver sequence file: '//trim(filename))
         call mess(LEVEL_ERROR, trim(msg))
         deallocate (solver_sequence)
      else
         istat = DFM_NOERR
      end if
      call tree_destroy(sequence_tree)
   end subroutine read_solver_sequence

   !> Switch solver and load a restart when a new period begins.
   module subroutine check_sequence_solver_new_period(iresult)
      use m_flowparameters, only: solver_sequence, solver_period_index, flow_solver
      use m_flowtimes, only: time0
      use dfm_error, only: DFM_NOERR

      integer, intent(out) :: iresult !< Error status, DFM_NOERR if successful.

      logical :: restart_read
      logical :: changed_to_next_period
      integer :: i_period !< period index to check new period before switching to it

      iresult = DFM_NOERR
      restart_read = .false.
      changed_to_next_period = .false.

      if (solver_period_index < size(solver_sequence)) then
         do i_period = solver_period_index, size(solver_sequence)
            if (comparereal(time0, solver_sequence(i_period + 1)%tstart) >= 0) then
               solver_period_index = i_period + 1
               changed_to_next_period = .true.
            else
               exit
            end if
         end do
         if (changed_to_next_period) then
            flow_solver = switch_sequence_solver(solver_period_index)
            if (comparereal(time0, solver_sequence(solver_period_index)%tstart) == 0) then
               ! we only want to read the restart file at the beginning of the period, not when entering it at any other point
               ! due to an actual simulation restart
               call load_sequence_restart(iresult, restart_read)
            end if
         end if
      end if
   end subroutine check_sequence_solver_new_period

   !> Select the flow solver for a sequence period.
   module function switch_sequence_solver(solver_period) result(flow_solver)
      use m_flowparameters, only: solver_sequence, FLOW_SOLVER_FM
      use messagehandling, only: mess, LEVEL_INFO, LEVEL_ERROR

      integer, intent(inout) :: solver_period !< Selected period, limited to the last period.
      integer :: flow_solver !< Selected flow solver.

      character(:), allocatable :: solver_name
      character(len=128) :: message

      if (solver_period > size(solver_sequence)) then
         write(message, '(a,i0,a,a,a)') 'Solver sequence: replacing requested period ', solver_period, ' by last period.'
         call mess(LEVEL_ERROR, trim(message))
         solver_period = size(solver_sequence)
      end if

      flow_solver = solver_sequence(solver_period)%solver
      if (flow_solver == FLOW_SOLVER_FM) then
         solver_name = 'generic1d2d3d'
      else
         solver_name = 'frozen1d2d'
      end if
      write(message, '(a,i0,a,a,a)') 'Solver sequence: starting period ', solver_period, ' with ', solver_name, '.'
      call mess(LEVEL_INFO, trim(message))
   end function switch_sequence_solver

   !> Load the current period's restart, if one is specified.
   module subroutine load_sequence_restart(iresult, restart_read)
      use m_flow_flowinit, only: load_restart_file
      use m_volsur, only: volsur
      use m_a1vol1tot, only: a1vol1tot
      use m_flow, only: s1, s00, hs, vol0, vol1, vol0tot, vol1tot, a0tot, a1tot
      use m_flowgeom, only: bl
      use m_flowparameters, only: solver_sequence, solver_period_index, use_restart_bedlevel, use_restart_bedcomp, use_restart_timestep
      use m_flowtimes, only: restart_date_time, time0, time1, time_user
      use m_unstruc_model_data, only: md_restartfile
      use messagehandling, only: mess, LEVEL_INFO, LEVEL_ERROR
      use dfm_error, only: DFM_NOERR, DFM_GENERICERROR

      integer, intent(out) :: iresult !< Error status, DFM_NOERR if successful.
      logical, intent(inout) :: restart_read !< Indicates if a restart has been read.

      character(len=len(md_restartfile)) :: original_file
      character(len=len(restart_date_time)) :: original_date_time
      logical :: original_use_bedlevel, original_use_bedcomp, original_use_timestep
      real(kind=dp) :: original_time0, original_time1, original_time_user
      logical :: file_exist

      if (len_trim(solver_sequence(solver_period_index)%restart_file) == 0) then
         iresult = DFM_NOERR
         return
      end if

      original_file = md_restartfile
      original_date_time = restart_date_time
      original_use_bedlevel = use_restart_bedlevel
      original_use_bedcomp = use_restart_bedcomp
      original_use_timestep = use_restart_timestep
      original_time0 = time0
      original_time1 = time1
      original_time_user = time_user

      md_restartfile = solver_sequence(solver_period_index)%restart_file
      restart_date_time = solver_sequence(solver_period_index)%restart_date_time
      use_restart_bedlevel = solver_sequence(solver_period_index)%use_restart_bedlevel
      use_restart_bedcomp = solver_sequence(solver_period_index)%use_restart_bedcomp
      use_restart_timestep = solver_sequence(solver_period_index)%use_restart_timestep

      call load_restart_file(file_exist, iresult)

      md_restartfile = original_file
      restart_date_time = original_date_time
      use_restart_bedlevel = original_use_bedlevel
      use_restart_bedcomp = original_use_bedcomp
      use_restart_timestep = original_use_timestep
      time0 = original_time0
      time1 = original_time1
      time_user = original_time_user

      if (iresult /= DFM_NOERR .or. .not. file_exist) then
         call mess(LEVEL_ERROR, 'Solver sequence: failed to read restart file.')
         iresult = DFM_GENERICERROR
      else
         s1(:) = max(bl(:), s1(:))
         s00(:) = s1(:)
         hs(:) = s1(:) - bl(:)
         call volsur()
         call a1vol1tot()
         vol0(:) = vol1(:)
         vol0tot = vol1tot
         a0tot = a1tot
         call mess(LEVEL_INFO, 'Solver sequence: read restart file '//trim(solver_sequence(solver_period_index)%restart_file))
         
         restart_read = .true.
      end if
   end subroutine load_sequence_restart

   !> Load the current period's restart if the sequence solver starts at this time.
   module subroutine conditional_load_sequence_restart(iresult, restart_read)
      use m_flowparameters, only: md_flow_solver, solver_sequence, solver_period_index
      use m_flowtimes, only: time0
      use dfm_error, only: DFM_NOERR

      integer, intent(out) :: iresult !< Indicates if an error occurred.
      logical, intent(inout) :: restart_read !< Indicates if a restart has been read.

      iresult = DFM_NOERR
      if (md_flow_solver == 'sequence' .and. solver_period_index > 0) then
         if (comparereal(time0, solver_sequence(solver_period_index)%tstart) == 0) then
            call load_sequence_restart(iresult, restart_read)
         end if
      end if
   end subroutine conditional_load_sequence_restart

end submodule solver_sequence_implementation
