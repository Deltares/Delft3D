module wave_main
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
   use precision
   use swan_flow_grid_maps
   use swan_input
   use flow_data
   use sync_flowwave
   use wave_data
   use wave_mpi
   use meteo
   use dwaves_version_module

   implicit none

   private

   public wave_main_init
   public wave_main_step
   public wave_main_finish

   public wavedata
!
! Module variables
!
   integer                                      :: n_swan_grids ! number of SWAN grids
   integer                                      :: n_flow_grids ! number of FLOW grids
   type(wave_data_type),target                  :: wavedata
   integer :: tmpchar

contains

!
! ====================================================================================
function wave_main_init(mode_in, online_in, com_file_type_in,mdw_file) result(retval)
   !
   ! To raise floating-point invalid, divide-by-zero, and overflow exceptions:
   ! Activate the following line
   ! See also statements below
   !
   ! use ifcore
   !
   use deltares_common_version_module
!
! return value
!
   integer :: retval
!
! Global variables
!
   integer     , intent(in) :: mode_in
   integer     , intent(in) :: online_in
   integer     , intent(in) :: com_file_type_in
   character(*), intent(in) :: mdw_file     ! filename mdw file
!
! Local variables
!
   integer                :: n
   character(256)         :: full_version  !  Version nr. of the module of the current package
   character(1024)        :: branch        !  Git branch containing the source code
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
   retval = 0
   !
   full_version  = ' '
   call getfullversionstring_dwaves(full_version)
   call getbranch_dwaves(branch)
   write (*,'(a)')
   write (*,'(80a1)') ('*', n = 1, 80)
   write (*,'(a)')    '***'
   write (*,'(2a)')   '*** ',trim(full_version)
   write (*,'(2a)')   '***           built from : ', trim(branch)
   write (*,'(a)')    '***'
   write (*,'(2a)')   '***           runid      : ', trim(mdw_file)
   write (*,'(a)')    '***'
   write (*,'(80a1)') ('*', n = 1, 80)
   write (*,'(a)')
   !
   call initialize_wavedata(wavedata)
   call initialize_wave_mpi()
   retval = wave_init(mode_in, online_in, com_file_type_in, mdw_file)
end function wave_main_init


!
! ====================================================================================
function wave_init(mode_in, online_in, com_file_type_in, mdw_file) result(retval)
   !
   ! To raise floating-point invalid, divide-by-zero, and overflow exceptions:
   ! Activate the following line
   ! See also statements below
   !
   ! use ifcore
   !
!
! return value
!
   integer :: retval
!
! Global variables
!
   integer     , intent(in) :: mode_in
   integer     , intent(in) :: online_in
   integer     , intent(in) :: com_file_type_in
   character(*), intent(in) :: mdw_file     ! filename mdw file
!
! Local variables
!
   logical                                      :: success      ! flag indicating whether delftio communication went correct
   integer                                      :: i_icefrac    ! index of ice fraction
   integer                                      :: i_floe       ! index of floe diameter
   integer                                      :: i_flow       ! counter
   integer                                      :: i_extfo      ! counter
   integer                                      :: i_swan       ! counter
   integer                                      :: it01flow     ! reference date obtained from FLOW
   integer                                      :: mtdim
   real(hp)                                     :: tscaleflow   ! basic time unit == flow time step (s)
   real(fp)       , dimension(:,:), allocatable :: x_fp         ! Copy of x-coordinate of grid in flexible precision, needed for external forcing module
   real(fp)       , dimension(:,:), allocatable :: y_fp         ! Copy of y-coordinate of grid in flexible precision, needed for external forcing module
   character(60) , dimension(:), allocatable    :: extforce_quantities
   character(256), dimension(:), pointer        :: extforce_types
   !
   ! To raise floating-point invalid, divide-by-zero, and overflow exceptions:
   ! Activate the following line
   ! See also statements below
   !
   ! INTEGER*4 OLD_FPE_FLAGS, NEW_FPE_FLAGS
!
!! executable statements -----------------------------------------------
!
   retval = 0
   call setonline(wavedata, online_in)
   call setcom(wavedata, com_file_type_in)
   !
   ! Read mdw file
   !
   call read_dwaves_mdw(mdw_file, swan_run, wavedata)
   if (mode_in == flow_mud_online) then
       swan_run%mudfile_deprecated = "read via DelftIO"
   end if
   !
      select case (online_in)
      case (ONLINE_NONE)
         write (*, '(a)') '*** MESSAGE: Delft3D-WAVE runs stand alone'
      case (ONLINE_DELFTIO)
         write (*, '(a)') '*** MESSAGE: Delft3D-WAVE runs online with Delft3D4-FLOW'
      case (ONLINE_DIMR)
         write (*, '(a)') '*** MESSAGE: Delft3D-WAVE runs online with D-Flow FM via DIMR'
      case (ONLINE_PRECICE)
          write (*, '(a)') '*** MESSAGE: Delft3D-WAVE runs online with D-Flow FM via PreCICE'
      end select
   !
   n_swan_grids = swan_run%nnest
   if (online_in /= ONLINE_NONE) then
      swan_run%nttide = 1
   endif
   !
   ! All instances need to read the input, but the actual work is done by the master only
   !
   if (my_rank /= master) return
   !
   ! Initialisation from flow (write file runid(s))
   !
   if (online_in == ONLINE_DELFTIO) then
      it01flow = 0
      call flow_init(wavedata%wave_flow_mode, it01flow, tscaleflow)
      call settscale(wavedata%time, tscaleflow)
      if (wavedata%time%refdate == 0) then
         !
         ! No reference date in mdw-file or waves_alone
         ! Use reference date from flow
         !
         call setrefdate(wavedata%time, it01flow)
      else
         if (wavedata%time%refdate == it01flow) then
            !
            ! Reference date from flow is identical to reference date from mdw-file/waves_alone
            !
         else
            write(*,'(a,i8,a,i8,a)') '*** ERROR: Reference date from FLOW (', &
                & it01flow, ') differs from WAVE (', wavedata%time%refdate, ').'
            call wavestop(1, '*** ERROR: Reference date from FLOW differs from WAVE')
         endif
      endif
   else if (online_in == ONLINE_DIMR .or. online_in == ONLINE_NONE) then
      !
      ! stand_alone, flow data may be used or written
      !
      if (swan_run%useflowdata .or. swan_run%swwav) then
         !
         ! In this case, refdate and tscale are read from the com-file
         ! Only tscale must be set in wavedata%time
         !
         call flow_init(wavedata%wave_flow_mode, it01flow, tscaleflow)
         if (online_in == ONLINE_NONE) then
            !
            ! tscaleflow is only set when reading from com-file
            ! not when reading from netcdf-file
            !
            call settscale (wavedata%time, tscaleflow)
		 end if
      endif
   endif
   ! TODO: online_in == ONLINE_PRECICE: check if tscale and refdate are set correctly
   !
   if (online_in == ONLINE_PRECICE) then
       if (com_file_type_in /= COM_NONE .or. swan_run%comfile /= ' ') then
           write(*,'(a)') '*** ERROR: PreCICE online mode does not use a COM file'
           call wavestop(1, '*** ERROR: PreCICE online mode does not use a COM file')
       end if
       if (n_swan_grids > 1) then
           write(*,'(a)') '*** ERROR: PreCICE online mode does not support nested SWAN grids yet'
           call wavestop(1, '*** ERROR: PreCICE online mode does not support nested SWAN grids yet')
           !
           ! Currently, only data from the last SWAN grid is exchanged.
           ! TODO: Combine all grids into one mesh
           !       In swan_tot: when swan_output_fields is available for a grid: copy data to the combined mesh
       end if
   end if
   if (online_in == ONLINE_DELFTIO) then
       if (com_file_type_in /= COM_NEFIS .or. swan_run%comfile == ' ') then
           write(*,'(a)') '*** ERROR: A NEFIS COM file must be provided for DELFT3D4 online mode'
           call wavestop(1, '*** ERROR: A NEFIS COM file must be provided for DELFT3D4 online mode')
       end if
   end if
   if (online_in == ONLINE_DIMR) then
       if (com_file_type_in /= COM_NETCDF .or. swan_run%comfile == ' ') then
           write(*,'(a)') '*** ERROR: A NETCDF COM file must be provided for DELFT3D FM online via DIMR mode'
           call wavestop(1, '*** ERROR: A NETCDF COM file must be provided for DELFT3D FM online via DIMR mode')
       end if
   end if
   if (wavedata%time%refdate == 0) then
      write(*,'(a)') '*** ERROR: Reference date not set'
      write(*,'(a)') '           Use Delft3D-WAVE-GUI version 4.90.00 or higher to create the mdw-file.'
      call wavestop(1, '*** ERROR: Reference date not set')
   endif
   call register_boundary_spectrum_files(swan_run, wavedata%time%refdate)
   !
   ! Read wave grids and flow grids; make grid-maps
   !
   call grids_and_gridmaps(n_swan_grids, n_flow_grids, swan_run, wavedata%wave_flow_mode)
   !
   ! Allocate swan output fields defined on flow grids; they have to be
   ! stored and updated over multiple nested swan runs
   !
   do i_flow=1,n_flow_grids
      flow_output_fields(i_flow)%n_outpars = 0
      call alloc_output_fields(flow_grids(i_flow),flow_output_fields(i_flow))
   enddo
   !
   ! Set mode to spherical if first swan grid is spherical
   !
   swan_run%sferic = swan_grids(1)%sferic
   !
   ! External forcing data from file?
   ! Only if 1 or more external forcing have been specified.
   !
   do i_swan = 1, n_swan_grids
      if (swan_run%dom(i_swan)%n_extforces > 0) then
         !
         ! Grid coordinates of all swan grids are needed by the external forcing module
         !
         success  = initmeteo(swan_grids(i_swan)%grid_name)
         call checkmeteoresult_wave(success)
         !
         ! Read the external forcing files
         !
         do i_extfo = 1, swan_run%dom(i_swan)%n_extforces
            success = addmeteoitem(swan_grids(i_swan)%grid_name                , &
                                 & swan_run%dom(i_swan)%extforce_names(i_extfo), &
                                 & swan_grids(i_swan)%sferic                   , &
                                 & swan_grids(i_swan)%mmax                     , &
                                 & swan_grids(i_swan)%nmax                     )
            call checkmeteoresult_wave(success)
         enddo
         !
         ! Allocate local copies of coordinate arrays
         ! Must be in flexible precision for the external forcing module
         !
         allocate(x_fp(swan_grids(i_swan)%mmax,swan_grids(i_swan)%nmax))
         allocate(y_fp(swan_grids(i_swan)%mmax,swan_grids(i_swan)%nmax))
         x_fp = real(swan_grids(i_swan)%x, fp)
         y_fp = real(swan_grids(i_swan)%y, fp)
         !
         success  = gridtometeo(   swan_grids(i_swan)%grid_name, &
                              &    swan_grids(i_swan)%nmax     , &
                              &    swan_grids(i_swan)%mmax     , &
                              & 1, swan_grids(i_swan)%nmax     , &
                              & 1, swan_grids(i_swan)%mmax     , &
                              &    swan_grids(i_swan)%kcs      , &
                              &    x_fp                        , &
                              &    y_fp                        )
         call checkmeteoresult_wave(success)
         !
         ! Deallocate local copies of coordinate arrays
         !
         deallocate(x_fp)
         deallocate(y_fp)
         nullify(extforce_types)
         mtdim = 0
         success = getmeteotypes(swan_grids(i_swan)%grid_name, extforce_types,mtdim)
         call checkmeteoresult_wave(success)
         do i_extfo = 1, size(extforce_types)
            if (extforce_types(i_extfo) == "meteo_on_computational_grid") then
               write(*,'(a)') '*** ERROR: "meteo on computational grid" (flow grid) is not supported by Delft3D-WAVE'
               call wavestop(1, '*** ERROR: "meteo on computational grid" (flow grid) is not supported by Delft3D-WAVE')
            endif
         enddo
         deallocate(extforce_types)
         !
         ! Some ice checks
         !
         if (swan_run%icedamp > 0) then
            i_icefrac = 0
            i_floe    = 0
            success = getmeteoquantities(swan_grids(i_swan)%grid_name, extforce_quantities)
            call checkmeteoresult_wave(success)
            do i_extfo = 1, size(extforce_quantities)
               if (extforce_quantities(i_extfo) == "sea_ice_area_fraction") then
                  i_icefrac = i_extfo
                  swan_run%dom(i_swan)%n_extforces = swan_run%dom(i_swan)%n_extforces - 1
               elseif (extforce_quantities(i_extfo) == "floe_diameter") then
                  i_floe = i_extfo
                  swan_run%dom(i_swan)%n_extforces = swan_run%dom(i_swan)%n_extforces - 1
               endif
            enddo
            !
            if (swan_run%icedamp == 1) then
               if (i_icefrac == 0 .and. i_floe == 0) then
                  write(*,'(a)') '*** ERROR: ice cover effect needs "sea_ice_area_fraction" and "floe_diameter" specification'
                  stop
               elseif (i_icefrac /= 0 .and. i_floe == 0) then
                  write(*,'(a)') '*** ERROR: "sea_ice_area_fraction" specified by a external forcing but "floe_diameter" is missing'
                  stop
               elseif (i_icefrac == 0 .and. i_floe /= 0) then
                  write(*,'(a)') '*** ERROR: "floe_diameter" specified by a external forcing but "sea_ice_area_fraction" is missing'
                  stop
               else
                  write(*,'(a)') '*** MESSAGE: Modelling ice cover effect, using "sea_ice_area_fraction" and "floe_diameter", specified by external forcing'
                  swan_run%dom(i_swan)%ice = 1
               endif
            elseif (swan_run%icedamp == 2) then
               if (i_icefrac == 0) then
                  write(*,'(a)') '*** ERROR: ice cover effect needs "sea_ice_area_fraction" specification by external forcing'
                  stop
               else
                  write(*,'(a)') '*** MESSAGE: Modelling ice cover effect, using "sea_ice_area_fraction", specified by external forcing'
                  swan_run%dom(i_swan)%ice = 1
               endif
            endif
            !
            deallocate(extforce_quantities)
         endif
      endif
   enddo
   !
   ! ====================================================================================
   ! CHECK
   ! ====================================================================================
   !
   call check_input(swan_run, wavedata)
   !
   ! preCICE: only the master process takes part in the coupling (the other processes only run SWAN)
   !
   if (online_in == ONLINE_PRECICE) then
      call wave_init_precice()
   end if

end function wave_init


!
! ====================================================================================
! Enable preCICE, build and register the adapter and initialize the coupling
subroutine wave_init_precice()
   use precice_adapter_facade, only: precice_adapter_enable, precice_adapter_register, &
                                     precice_adapter_initialize, precice_adapter_interface_t
   use wave_precice_adapter_builder, only: precice_adapter_builder_t
   use wave_precice_adapter, only: DEFAULT_PARTICIPANT_NAME, WAVE_MESH_2D
!
! Local variables
!
   integer                                      :: precice_status ! zero means success
   type(precice_adapter_builder_t)              :: precice_adapter_builder
   class(precice_adapter_interface_t), pointer  :: precice_adapter
   real(kind=dp), dimension(:), allocatable :: x_active ! x-coordinates of the active points of the first SWAN grid
   real(kind=dp), dimension(:), allocatable :: y_active ! y-coordinates of the active points of the first SWAN grid
   logical, dimension(:, :), allocatable        :: is_active
!
!! executable statements -----------------------------------------------
!
   call precice_adapter_enable()
   ! TODO: Move name and config file to more appropriate places
   call precice_adapter_builder%set_name(DEFAULT_PARTICIPANT_NAME)
   call precice_adapter_builder%set_config_file("../precice_config.xml")
   ! The mesh consists of the active points of the first SWAN grid. Nested grids are not coupled yet.
   is_active = swan_grids(1)%kcs /= 0
   x_active = pack(swan_grids(1)%x, is_active)
   y_active = pack(swan_grids(1)%y, is_active)
   call precice_adapter_builder%set_mesh_2d(trim(WAVE_MESH_2D%name), x_active, y_active)
   precice_adapter => precice_adapter_builder%build()
   call precice_adapter_register(precice_adapter) ! The facade takes ownership of the precice_adapter.
   precice_status = 0
   call precice_adapter_initialize(precice_status, 1)
   if (precice_status /= 0) then
      write(*,'(a)') '*** ERROR: Initialization of the preCICE adapter failed'
      call wavestop(1, '*** ERROR: Initialization of the preCICE adapter failed')
   end if
end subroutine wave_init_precice




!
! ====================================================================================
function wave_main_step(stepsize) result(retval)
!
! return value
!
   integer :: retval
!
! Globals
!
   real(hp) :: stepsize
!
! Local variables
!
   integer :: command
!
!! executable statements -----------------------------------------------
!
   if (my_rank == master) then
      !
      ! master node does all the work ...
      !
      retval = wave_master_step(stepsize)
   else
      !
      ! nothing to do for slave nodes except for waiting and calling swan as needed
      !
      retval = 0
      do
         call run_swan_slave (command, retval)
         if (command == SWAN_DONE) exit
      enddo
   endif
end function wave_main_step


!
! ====================================================================================
function wave_master_step(stepsize) result(retval)
!
! return value
!
   integer :: retval
!
! Globals
!
   real(hp) :: stepsize
!
! Locals
!
   integer :: ierr
!
!! executable statements -----------------------------------------------
!
   select case (wavedata%wave_flow_mode%online)
   case (ONLINE_NONE)
      retval = wave_master_step_standalone(stepsize)
   case (ONLINE_PRECICE)
      retval = wave_master_step_precice()
   case default
      retval = wave_master_step_flow(stepsize)
   end select
   if (numranks > 1) call wave_mpi_bcast(SWAN_DONE, ierr)
end function wave_master_step


!
! ====================================================================================
! Step of D-Waves coupled to Delft3D-FLOW (DelftIO) or D-Flow FM (DIMR)
function wave_master_step_flow(stepsize) result(retval)
!
! return value
!
   integer :: retval
!
! Globals
!
   real(hp) :: stepsize
!
! Locals
!
   logical                                      :: mud
   logical                                      :: success      ! flag indicating whether delftio communication went correct
   integer                                      :: command
   integer                                      :: timtscale    ! time in tscale units, integer representation
!
!! executable statements -----------------------------------------------
!
   retval = 0
   !
   ! In combination with flow, perform the swan computation (including mapping etc.)
   !
   command = flow_wave_comm_perform_step
   do while (command == flow_wave_comm_perform_step)
      if (wavedata%wave_flow_mode%online == ONLINE_DELFTIO) then
         write(*,'(a)') 'Waiting for communication with Delft3D-FLOW ...'
         mud     = .false.
         success = wave_from_flow_command(command, mud, timtscale)
         if ( .not. success ) then
            write(*,'(a)') '*** ERROR: Communication with Delft3D-FLOW failed.'
            call wavestop(1, '*** ERROR: Communication with Delft3D-FLOW failed.')
         endif
         if (swan_run%mudfile_deprecated /= ' ') then
            write(*,'(a)') 'Waiting for communication with MUD ...'
            mud     = .true.
            success = wave_from_flow_command(command, mud, timtscale)
            if ( .not. success ) then
               write(*,'(a)') '*** ERROR: Communication with MUD layer failed.'
               call wavestop(1, '*** ERROR: Communication with MUD layer failed.')
            endif
         endif
      else
         command = 0
      endif
      !
      ! Update wave and wind conditions
      !
      if (wavedata%wave_flow_mode%online == ONLINE_DELFTIO) then
         call settimtscale(wavedata%time, timtscale, swan_run%modsim, swan_run%nonstat_interval)
      else
         call wave_advance_time(stepsize)
      endif
      !
      ! Run n_swan nested SWAN runs
      !
      call wave_run_swan_online()
      !
      if (wavedata%wave_flow_mode%online == ONLINE_DELFTIO) then
         mud = .false.
         call wave_to_flow_status(flow_wave_comm_result_ok, mud)
         if (swan_run%mudfile_deprecated /= ' ') then
            mud = .true.
            call wave_to_flow_status(flow_wave_comm_result_ok, mud)
         endif
      endif
   enddo
   call deallocate_flow_data()
end function wave_master_step_flow


!
! ====================================================================================
! Step of D-Waves coupled to D-Flow FM via preCICE.
! Unlike the other online modes, D-Waves is not driven by a time loop outside of it (DIMR or D-Flow FM),
! so it loops over the preCICE time windows until the coupling ends.
! D-Waves computes a steady state solution per coupling window, so the order is read -> run -> write.
! The facade only reads and writes at a synchronization moment.
function wave_master_step_precice() result(retval)
   use precice, only: precicef_is_coupling_ongoing, precicef_get_max_time_step_size
   use precice_adapter_facade, only: precice_adapter_check_sync_moment, precice_adapter_read, precice_adapter_write
   use, intrinsic :: iso_c_binding, only: c_int, c_double
!
! return value
!
   integer :: retval
!
! Local variables
!
   integer(kind=c_int) :: is_coupling_ongoing
   real(kind=c_double) :: stepsize ! size of the preCICE time window [s], received from the preCICE API
!
!! executable statements -----------------------------------------------
!
   retval = 0
   do
      call precicef_is_coupling_ongoing(is_coupling_ongoing)
      if (is_coupling_ongoing == 0) then
         exit
      end if
      call precicef_get_max_time_step_size(stepsize)
      call precice_adapter_check_sync_moment(stepsize)
      call precice_adapter_read()
      call wave_advance_time(stepsize)
      call wave_run_swan_online()
      call precice_adapter_write()
   end do
end function wave_master_step_precice


!
! ====================================================================================
! Step of stand alone D-Waves
function wave_master_step_standalone(stepsize) result(retval)
!
! return value
!
   integer :: retval
!
! Globals
!
   real(hp) :: stepsize
!
! Locals
!
   integer                                      :: i
   integer                                      :: iold
   real(hp)                                     :: tend
!
!! executable statements -----------------------------------------------
!
   retval = 0
   !
   ! Standalone swan computation
   !
   if (wavedata%wave_flow_mode%com_file /= COM_NETCDF) then
      call swan_tot(n_swan_grids, n_flow_grids, wavedata, 0)
   elseif (swan_run%timwav(1) < 0.0) then
      !
      ! No times specified in mdw file: just do one computation with specified timestep
      !
      swan_run%timwav(1) = wavedata%time%timsec + stepsize / 60.0_hp
      swan_run%nttide    = 1
      call swan_tot(n_swan_grids, n_flow_grids, wavedata, 0)
   else
      !
      ! Times specified in mdw file: compute all specified times between tcur en tcur+tstep
      !
      tend = wavedata%time%timmin + stepsize / 60.0_hp
      iold = 0
      do while (wavedata%time%timmin <= tend)
         !
         ! Search an i for which timwav(i) lies between the "current time" and the "step_end_time",
         ! including the boundaries "current time" and the "step_end_time":
         ! This is needed when timwav(1)=0
         !
         i = iold + 1
         do while (i <= swan_run%nttide)
            if (swan_run%timwav(i) >= wavedata%time%timmin .and. swan_run%timwav(i) <= tend) then
               exit
            else
               i = i + 1
            endif
         enddo
         if (i <= swan_run%nttide .and. i /= iold) then
            !
            ! Found an i to do a computation
            ! iold is needed when timwav(i)="current time" or "step_end_time",
            ! to avoid doing the same computation twice
            !
            call swan_tot(n_swan_grids, n_flow_grids, wavedata, i)
            iold = i
         else
            !
            ! No computation left to be done
            ! Set the current time to "step_end_time" (to be sure it has the correct value)
            ! and exit the do-loop
            !
            call settimmin(wavedata%time, real(tend,hp), swan_run%modsim, swan_run%nonstat_interval)
            exit
         endif
      enddo
   endif
end function wave_master_step_standalone


!
! ====================================================================================
! Advance the wave time by the step size
subroutine wave_advance_time(stepsize)
!
! Globals
!
   real(hp), intent(in) :: stepsize
!
!! executable statements -----------------------------------------------
!
   call settimsec(wavedata%time, wavedata%time%timsec + real(stepsize,hp), swan_run%modsim, swan_run%nonstat_interval)
end subroutine wave_advance_time


!
! ====================================================================================
! Run the n_swan nested SWAN runs of one step when coupled to flow
subroutine wave_run_swan_online()
!
!! executable statements -----------------------------------------------
!
   write(*,'(a)')'*****************************************************************'
   write(*,'(a)')'*  Start of Delft3D-WAVE ...'
   call swan_tot(n_swan_grids, n_flow_grids, wavedata, 0)
   write(*,'(a)')'*  End of Delft3D-WAVE'
   write(*,'(a)')'*****************************************************************'
end subroutine wave_run_swan_online



!
! ====================================================================================
function wave_main_finish() result(retval)
   use wave_mpi
!
! return value
!
   integer :: retval
!
!! executable statements -----------------------------------------------
!
   if (my_rank == master) then
      !
      ! master node does all the work ...
      !
      retval = wave_master_finish()
   else
      !
      ! slave nodes only need to finalize MPI
      !
      retval = 0
   endif
end function wave_main_finish


!
! ====================================================================================
function wave_master_finish() result(retval)
   use swan_input
   use swan_flow_grid_maps
   use wave_mpi
   use precice_adapter_facade, only: precice_adapter_finalize
!
! return value
!
   integer :: retval
!
! local variables
!
   integer :: i_swan       ! counter
!
!! executable statements -----------------------------------------------
!
   retval = 0
   !
   ! Does nothing if preCICE is not enabled
   !
   call precice_adapter_finalize()
   !
   call dealloc_output_fields(swan_output_fields)
   call del_temp_files(n_swan_grids)
   !
   ! Deallocate memory used by external forcing module
   !
   do i_swan = 1, n_swan_grids
      call deallocmeteo(swan_grids(i_swan)%grid_name)
   enddo
   !
   call cleanup_boundary_spectrum_files()
   !
   call dealloc_swan(swan_run)
   write(*,'(a)') 'Delft3D-WAVE finished normally.'
end function wave_master_finish


!
! ====================================================================================
function wave_main_set_com_interval(interval) result(retval)
!
! return value
!
   integer :: retval
!
! Globals
!
   real(hp) :: interval
!
!! executable statements -----------------------------------------------
!
   swan_run%deltcom = real( interval / 60.0_hp, sp)
   retval = 0
end function wave_main_set_com_interval

end module wave_main
