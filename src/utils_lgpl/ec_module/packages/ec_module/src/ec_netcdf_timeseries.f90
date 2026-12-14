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
!
!

!> Reading/writing timeseries files in NetCDF format
module m_ec_netcdf_timeseries
   use m_ec_parameters
   use m_ec_support
   use m_ec_message
   use m_ec_typedefs
   use netcdf
   use m_alloc
   use multi_file_io
   use string_module
   use io_ugrid
   use netcdf_utils, only: ncu_get_att
   implicit none

   private

   public :: ecNetCDFCreate
   public :: ecNetCDFInit
   public :: ecNetCDFFree
   public :: ecNetCDFFree1dArray
   public :: ecNetCDFScan
   public :: ecNetCDFFindTimeCoordinate
   public :: ecNetCDFGetTimeseriesValue
   public :: ecNetCDFGetAttrib

contains

   ! =======================================================================
   !> Construct a new netCDF instance with the specified id.
   !! Failure is indicated by returning a null pointer.
   function ecNetCDFCreate(netcdf_id) result(netcdf_ptr)
      type(tEcNetCDF), pointer :: netcdf_ptr !< the new netCDF instance
      integer, intent(in) :: netcdf_id !< unique netCDF instance id

      integer :: istat
      logical :: success

      success = .false.
      allocate (netcdf_ptr, stat=istat)
      if (istat /= 0) then
         call set_ec_message("ec_netcdf_timeseries::ecNetCDFCreate: Unable to allocate additional memory.")
         netcdf_ptr => null()
         return
      end if
      ! initialization
      netcdf_ptr%id = netcdf_id
   end function ecNetCDFCreate

   ! =======================================================================
   !> NetCDF (for timeseries) destructor
   function ecNetCDFFree(netcdf) result(success)
      logical :: success
      type(tEcNetCDF), intent(inout) :: netcdf

      integer :: ierr

      success = .false.
      ierr = nf90_close(netcdf%id)
      if (ierr /= NF90_NOERR) then
         call set_ec_message("ec_netcdf_timeseries::ecNetCDFFree: Unable to close file")
      end if
      if (allocated(netcdf%dimlen)) then
         deallocate (netcdf%dimlen)
      end if
      if (allocated(netcdf%standard_names)) then
         deallocate (netcdf%standard_names)
      end if
      if (allocated(netcdf%long_names)) then
         deallocate (netcdf%long_names)
      end if
      if (allocated(netcdf%variable_names)) then
         deallocate (netcdf%variable_names)
      end if
      if (allocated(netcdf%station_ids)) then
         deallocate (netcdf%station_ids)
      end if
      if (allocated(netcdf%vp)) then
         deallocate (netcdf%vp)
      end if

      success = .true.
   end function ecNetCDFFree

   ! =======================================================================
   !> Frees a 1D array of tEcFileReaderPtrs, after which the ptr is deallocated.
   function ecNetCDFFree1dArray(ptr, n_nc_objs) result(success)
      logical :: success
      type(tEcNetCDFPtr), dimension(:), pointer, intent(inout) :: ptr
      integer, intent(inout) :: n_nc_objs !< number of NetCDF objects

      integer :: i
      integer :: istat

      success = .true.
      if (associated(ptr)) then
         ! Free and deallocate all tEcFileReaderPtrs in the 1d array.
         do i = 1, n_nc_objs
            if (ecNetCDFFree(ptr(i)%ptr)) then
               deallocate (ptr(i)%ptr, stat=istat)
               if (istat /= 0) then
                  success = .false.
               end if
            else
               success = .false.
            end if
         end do
         ! Finally deallocate the tEcNetCDFPtr(:) pointer.
         if (success) then
            deallocate (ptr, stat=istat)
            if (istat /= 0) then
               success = .false.
            end if
         end if
      end if
      n_nc_objs = 0
   end function ecNetCDFFree1dArray

   ! =======================================================================
   !> Initialize NetCDF instance
   !! Open a netCDF file, store ncid, standard names and long names ....
   !! Open only if this file is not already opened, so check the list of nc-objects first and return a pointer ....
   !! Time and station coordinates are selected per data variable during ecBCInit.
   function ecNetCDFInit(ncname, ncptr, iostat) result(success)
      logical :: success
      character(len=*), intent(in) :: ncname
      type(tEcNetCDF), pointer, intent(inout) :: ncptr
      integer, optional, intent(out) :: iostat

      character(len=nf90_max_name) :: name
      character(len=:), allocatable :: positive, zunits
      integer :: i_dim, n_dims, iVars, nVars, nGlobalAtts, unlimdimid, ierr
      integer :: len_vectordef
      logical :: isVector
      integer, dimension(:, :), allocatable :: var_dimids
      integer, dimension(:), allocatable :: var_ndims

      success = .false.
      len_vectordef = 40
            
      allocate (character(len=0) :: positive)
      allocate (character(len=0) :: zunits)

      ierr = nf90_open(trim(ncname), NF90_NOWRITE, ncptr%ncid)
      if (ierr /= NF90_NOERR) then
         call set_ec_message("ec_netcdf_timeseries::ecNetCDFInit: Error opening "//trim(ncname))
         return
      end if
      ierr = nf90_inquire(ncptr%ncid, n_dims, nVars, nGlobalAtts, unlimdimid)
      ncptr%nDIms = n_dims
      ncptr%nVars = nVars
      allocate (ncptr%dimlen(n_dims))
      allocate (ncptr%station_ids(nVars), stat=ierr)
      if (ierr /= 0) then
         call set_ec_message("ec_netcdf_timeseries::ecNetCDFInit: Unable to allocate station ID cache.")
         return
      end if

      ncptr%ncfilename = ncname
      iostat = 0 ! not yet used, placeholder
      do i_dim = 1, n_dims
         ierr = nf90_inquire_dimension(ncptr%ncid, i_dim, name, ncptr%dimlen(i_dim))
      end do
 
      allocate (ncptr%variable_names(nVars), stat=ierr)
      if (ierr /= 0) then
         return
      end if
      allocate (ncptr%standard_names(nVars), stat=ierr)
      if (ierr /= NF90_NOERR) then 
         return
      end if
      allocate (ncptr%long_names(nVars), stat=ierr)
      if (ierr /= NF90_NOERR) then
         return
      end if      
      allocate (ncptr%variable_ndims(nVars), stat=ierr)
      if (ierr /= 0) then
         return
      end if
      allocate (ncptr%vector_definitions(nVars), stat=ierr)
      if (ierr /= 0) then
         return
      end if
      allocate (ncptr%fillvalues(nVars), stat=ierr)
      if (ierr /= 0) then
         return
      end if
      allocate (ncptr%scales(nVars), stat=ierr)
      if (ierr /= 0) then
         return
      end if
      allocate (ncptr%offsets(nVars), stat=ierr)
      if (ierr /= 0) then
         return
      end if
      
      ncptr%variable_names = ' '
      ncptr%standard_names = ' '
      ncptr%long_names = ' '
      ncptr%fillvalues = -huge(dp)
      ncptr%scales = 1.0_dp
      ncptr%offsets = 0.0_dp
      allocate (var_dimids(n_dims, nVars), stat=ierr) ! NOTE: n_dims is only an upper bound here!
      if (ierr /= 0) then
         return
      end if
      allocate (var_ndims(nVars), stat=ierr)
      if (ierr /= 0) then
         return
      end if
      var_ndims = 0
      
      do iVars = 1, nVars ! Inventorize variables
         ierr = nf90_inquire_variable(ncptr%ncid, iVars, name=ncptr%variable_names(iVars)) ! Variable name
         ierr = nf90_get_att(ncptr%ncid, iVars, 'standard_name', ncptr%standard_names(iVars)) ! Standard name if available
         if (ierr /= NF90_NOERR) then
            ncptr%standard_names(iVars) = ncptr%variable_names(iVars) ! Variable name as fallback for standard_name
         end if
         ierr = nf90_get_att(ncptr%ncid, iVars, 'long_name', ncptr%long_names(iVars)) ! Long name for non CF names         
         !
         ierr = nf90_get_att(ncptr%ncid, iVars, '_FillValue', ncptr%fillvalues(iVars))
         if (ierr /= NF90_NOERR) then
            ncptr%fillvalues(iVars) = -huge(dp)
         end if
         ierr = nf90_get_att(ncptr%ncid, iVars, 'scale_factor', ncptr%scales(iVars))
         if (ierr /= NF90_NOERR) then
            ncptr%scales(iVars) = 1.0_dp
         end if
         ierr = nf90_get_att(ncptr%ncid, iVars, 'add_offset', ncptr%offsets(iVars))
         if (ierr /= NF90_NOERR) then
            ncptr%offsets(iVars) = 0.0_dp
         end if
         ierr = nf90_inquire_variable(ncptr%ncid, iVars, ndims=var_ndims(iVars), dimids=var_dimids(:, iVars))
         ncptr%variable_ndims(iVars) = var_ndims(iVars)
                  
         ! Check for important var: was it vertical layering?
         positive = ''
         zunits = ''
         ! First read general information, then, only for old files, read z values 
         if (strcmpi(trim(ncptr%variable_names(iVars)),'z')) then
            ncptr%vertical_coordinate_id = iVars
         else if (strcmpi(trim(ncptr%variable_names(iVars)),'zcoordinate_c')) then
            ncptr%vertical_coordinate_id = iVars
         end if

      end do

      if (ncptr%vertical_coordinate_id /= -1) then
            ierr = ncu_get_att(ncptr%ncid, ncptr%vertical_coordinate_id, 'positive', positive)
            ncptr%is_vertical_coord_time_varying = ncptr%variable_ndims(ncptr%vertical_coordinate_id) == 3 ! If z variable has three dimensions, we assume the vertical coordinate is time varying (e.g. z(t, station, layer))
            if (len_trim(positive) > 0) then ! Identified a layercoord variable, by its positive:up/down attribute
               ! NOTE: officially, a vertical coord var may also be identified by a unit of pressure, but we don't support that here.
               ncptr%layerdimid = var_dimids(1, ncptr%vertical_coordinate_id) ! For convenience also store the dimension ID explicitly
               ncptr%nLayer = ncptr%dimlen(ncptr%layerdimid)
               allocate (ncptr%vp(ncptr%nLayer), stat=ierr)
               if (.not. ncptr%is_vertical_coord_time_varying) then
                  ierr = nf90_get_var(ncptr%ncid, ncptr%vertical_coordinate_id, ncptr%vp, (/1/), (/ncptr%nLayer/))
                  if (ierr /= NF90_NOERR) then 
                     return
                  end if
               end if
               if (ierr /= 0) then
                  return
               end if
               ierr = ncu_get_att(ncptr%ncid, ncptr%vertical_coordinate_id, 'units', zunits)
               if (ierr /= NF90_NOERR) then
                  return
               end if
               if (strcmpi(zunits, 'm')) then
                  if (strcmpi(positive, 'up')) then
                     ncptr%vptyp = BC_VPTYP_ZDATUM ! z upward from datum, unmodified z-values
                  end if
                  if (strcmpi(positive, 'down')) then
                     ncptr%vptyp = BC_VPTYP_ZSURF ! z downward
                  end if
               else
                  if (strcmpi(positive, 'up')) then
                     ncptr%vptyp = BC_VPTYP_PERCBED ! sigma upward
                  end if
                  if (strcmpi(positive, 'down')) then
                     ncptr%vptyp = BC_VPTYP_PERCSURF ! sigma downward
                  end if
               end if
               if (ncptr%vptyp < 1) then
                  call set_EC_Message("ec_bcreader::ecNetCDFCreate: Unable to determine vertical coordinate system.")
               end if
            end if
      end if
      
      ! Determine if variable represent first, component of vector quantity
      ! if so, specify names of firts and second component
      do iVars = 1, nVars 
         ! existing nc files
         if (strcmpi(ncptr%variable_names(iVars),'ux')) then
            allocate (character :: ncptr%vector_definitions(iVars)%s, stat=ierr)
            if (ierr /= 0) then 
               return
            end if
            ncptr%vector_definitions(iVars)%s = 'ux,uy'
         end if 
         ! velocities for nchis files
         if (strcmpi(ncptr%variable_names(iVars),'x_velocity')) then
            allocate (character :: ncptr%vector_definitions(iVars)%s, stat=ierr)
            if (ierr /= 0) then
               return
            end if
            ncptr%vector_definitions(iVars)%s = 'x_velocity,y_velocity'
         end if 
      end do

      deallocate (positive)
      deallocate (zunits)

      success = .true.
   end function ecNetCDFInit

   !> Find the time coordinate among the dimensions of a data variable.
   function ecNetCDFFindTimeCoordinate(ncptr, dimids, time_varid, time_dimid, timeunit) result(success)
      use time_module, only: parse_ud_timeunit

      type(tEcNetCDF), pointer, intent(in) :: ncptr !< Initialized NetCDF instance
      integer, dimension(:), intent(in) :: dimids !< Dimensions of the data variable
      integer, intent(out) :: time_varid !< Time coordinate variable ID, or -1 if not found
      integer, intent(out) :: time_dimid !< Time coordinate dimension ID, or -1 if not found
      character(len=*), intent(out) :: timeunit !< Units of the time coordinate
      logical :: success !< Whether the time coordinate was found

      integer :: i, dimid, varid, ierr, units_status
      integer :: iunit, iyear, imonth, iday, ihour, imin, isec
      integer, dimension(1) :: coordinate_dimids
      character(len=NF90_MAX_NAME) :: dimname, standard_name, axis, units
      logical :: is_time

      success = .false.
      time_varid = -1
      time_dimid = -1
      timeunit = ''
      do i = 1, size(dimids)
         dimid = dimids(i)
         ierr = nf90_inquire_dimension(ncptr%ncid, dimid, name=dimname)
         if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
            return
         end if
         ierr = nf90_inq_varid(ncptr%ncid, dimname, varid)
         if (ierr == NF90_ENOTVAR) then
            cycle
         end if
         if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
            return
         end if
         if (ncptr%variable_ndims(varid) /= 1) then
            cycle
         end if
         ierr = nf90_inquire_variable(ncptr%ncid, varid, dimids=coordinate_dimids)
         if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
            return
         end if
         if (coordinate_dimids(1) /= dimid) then
            cycle
         end if
         standard_name = ''
         axis = ''
         units = ''
         ierr = nf90_get_att(ncptr%ncid, varid, 'standard_name', standard_name)
         if (ierr /= NF90_ENOTATT) then
            if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
               return
            end if
         end if
         ierr = nf90_get_att(ncptr%ncid, varid, 'axis', axis)
         if (ierr /= NF90_ENOTATT) then
            if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
               return
            end if
         end if
         units_status = nf90_get_att(ncptr%ncid, varid, 'units', units)
         if (units_status /= NF90_ENOTATT) then
            if (.not. ecSupportNetcdfCheckError(units_status, filename=ncptr%ncfilename)) then
               return
            end if
         end if
         is_time = strcmpi(standard_name, 'time') .or. strcmpi(axis, 'T')
         if (.not. is_time) then
            iunit = -1
            ierr = parse_ud_timeunit(trim(units), iunit, iyear, imonth, iday, ihour, imin, isec)
            is_time = ierr == 0 .and. iunit > 0
         end if
         if (is_time) then
            if (.not. ecSupportNetcdfCheckError(units_status, filename=ncptr%ncfilename)) then
               return
            end if
            time_varid = varid
            time_dimid = dimid
            timeunit = units
            success = .true.
            return
         end if
      end do
      call set_ec_message("ec_netcdf_timeseries::ecNetCDFFindTimeCoordinate: No time coordinate found in "//trim(ncptr%ncfilename))
   end function ecNetCDFFindTimeCoordinate

   !> Find the station IDs associated with a data variable and cache their values.
   function ecNetCDFFindStationCoordinate(ncptr, q_id, dimids, station_varid) result(success)
      type(tEcNetCDF), pointer, intent(inout) :: ncptr !< Initialized NetCDF instance
      integer, intent(in) :: q_id !< Data variable ID
      integer, dimension(:), intent(in) :: dimids !< Data variable dimensions
      integer, intent(out) :: station_varid !< Station ID variable, or -1 if not found
      logical :: success !< Whether the station IDs were found and read

      character(len=:), allocatable :: coordinates
      character(len=NF90_MAX_NAME), dimension(:), allocatable :: coordinate_names
      character(len=NF90_MAX_NAME) :: cf_role
      integer, dimension(2) :: station_dimids
      integer :: i, varid, ierr, xtype, nstations, tslen

      success = .false.
      station_varid = -1
      ierr = ncu_get_att(ncptr%ncid, q_id, 'coordinates', coordinates)
      if (ierr == NF90_NOERR) then
         if (len_trim(coordinates) > 0) then
            call strsplit(coordinates, 1, coordinate_names, 1)
            do i = 1, size(coordinate_names)
               ierr = nf90_inq_varid(ncptr%ncid, trim(coordinate_names(i)), varid)
               if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
                  return
               end if
               cf_role = ''
               ierr = nf90_get_att(ncptr%ncid, varid, 'cf_role', cf_role)
               if (ierr == NF90_ENOTATT) then
                  cycle
               end if
               if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
                  return
               end if
               if (strcmpi(cf_role, 'timeseries_id')) then
                  station_varid = varid
                  exit
               end if
            end do
         end if
      else if (ierr /= NF90_ENOTATT) then
         if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
            return
         end if
      end if

      ! Legacy timeseries files may not have a CF coordinates attribute.
      if (station_varid < 0) then
         do varid = 1, ncptr%nVars
            if (strcmpi(ncptr%variable_names(varid), 'station_id') .or. &
                strcmpi(ncptr%variable_names(varid), 'location')) then
               if (ncptr%variable_ndims(varid) /= 2) then
                  cycle
               end if
               ierr = nf90_inquire_variable(ncptr%ncid, varid, dimids=station_dimids)
               if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
                  return
               end if
               if (any(dimids == station_dimids(2))) then
                  station_varid = varid
                  exit
               end if
            end if
         end do
      end if
      if (station_varid < 0) then
         call set_ec_message("ec_netcdf_timeseries: No station coordinate found for '"// &
                             trim(ncptr%variable_names(q_id))//"' in "//trim(ncptr%ncfilename))
         return
      end if

      if (ncptr%variable_ndims(station_varid) /= 2) then
         call set_ec_message("ec_netcdf_timeseries: Station IDs must be a two-dimensional character array in "// &
                             trim(ncptr%ncfilename))
         return
      end if
      ierr = nf90_inquire_variable(ncptr%ncid, station_varid, xtype=xtype, dimids=station_dimids)
      if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
         return
      end if
      if (xtype /= NF90_CHAR .or. .not. any(dimids == station_dimids(2))) then
         call set_ec_message("ec_netcdf_timeseries: Invalid station coordinate for '"// &
                             trim(ncptr%variable_names(q_id))//"' in "//trim(ncptr%ncfilename))
         return
      end if
      if (.not. allocated(ncptr%station_ids(station_varid)%values)) then
         nstations = ncptr%dimlen(station_dimids(2))
         allocate (ncptr%station_ids(station_varid)%values(nstations), stat=ierr)
         if (ierr /= 0) then
            call set_ec_message("ec_netcdf_timeseries: Unable to allocate station IDs for "//trim(ncptr%ncfilename))
            return
         end if
         tslen = min(ncptr%dimlen(station_dimids(1)), maxNameLen)
         ncptr%station_ids(station_varid)%values = ''
         do i = 1, nstations
            ierr = nf90_get_var(ncptr%ncid, station_varid, ncptr%station_ids(station_varid)%values(i), &
                                (/1, i/), (/tslen, 1/))
            if (.not. ecSupportNetcdfCheckError(ierr, filename=ncptr%ncfilename)) then
               deallocate (ncptr%station_ids(station_varid)%values)
               return
            end if
            call replace_char(ncptr%station_ids(station_varid)%values(i), 0, 32)
         end do
      end if
      success = .true.
   end function ecNetCDFFindStationCoordinate

   ! =======================================================================
   !> Scan netcdf instance for a specific quantity name and location label
   recursive function ecNetCDFScan(ncptr, quantity, location, q_id, l_id, dimids, vectormax, station_varid) result(success)
      logical :: success
      type(tEcNetCDF), pointer, intent(inout) :: ncptr
      character(len=*), intent(in) :: quantity
      character(len=*), intent(in) :: location
      integer, dimension(:), allocatable, intent(inout) :: q_id !< Awkward recursive construction, using q_id(1), forcing the calling routine to allocate it
      integer, intent(out) :: l_id
      integer, dimension(:), allocatable, intent(out) :: dimids
      integer, intent(out), optional :: vectormax
      integer, intent(out), optional :: station_varid !< Station ID variable for the selected data variable

      integer :: n_dims
      integer :: ivar, itim, iv, station_id
      integer :: ierr, vmax
      character(len=30), dimension(:), allocatable :: elmnames
      integer, dimension(:), allocatable :: dimids_check
      character(len=NF90_MAX_NAME), dimension(:), allocatable :: ncstdnames !< list with standard names to be filled
      character(len=NF90_MAX_NAME), dimension(:), allocatable :: ncvarnames !< list with variable names to be filled
      character(len=NF90_MAX_NAME), dimension(:), allocatable :: ncstdnames_fallback !< list with fallback standard names to be filled
      character(len=NF90_MAX_NAME) :: quantity_candidate !< quantity candidate name during search      

      success = .false.
      vmax = 1
      l_id = -1
      if (present(station_varid)) then
         station_varid = -1
      end if

      !first check with the quantity name directly
      do ivar = 1, ncptr%nVars
         if (strcmpi(ncptr%variable_names(ivar), quantity)) then
            exit
         end if
      end do 

      if (ivar < 0) then
         ! get candidate names for the quantity
         call ecSupportNetcdfGetQuantityCandidateNames(quantity, ncstdnames, ncvarnames, ncstdnames_fallback)
      end if

      ! search for standard_name
      if (ivar < 0 .and. allocated(ncptr%standard_names) .and. allocated(ncstdnames)) then
         ivar = find_candidates_in_targets(ncptr%standard_names, ncstdnames)
      end if

      ! if standard_name not found, search for long_name
      if (ivar < 0 .and. allocated(ncptr%long_names) .and. allocated(ncstdnames_fallback)) then
         ivar = find_candidates_in_targets(ncptr%long_names, ncstdnames_fallback)
      end if

      ! if also long_name not found, search for variable_name
      if (ivar < 0 .and. allocated(ncptr%variable_names) .and. allocated(ncvarnames)) then
         ivar = find_candidates_in_targets(ncptr%variable_names, ncvarnames)
      end if

     if (ivar <= ncptr%nVars) then
         q_id(1) = ivar
         if (allocated(ncptr%vector_definitions(ivar)%s)) then
            call strsplit(ncptr%vector_definitions(ivar)%s, 1, elmnames, 1, sep=",")
            vmax = size(elmnames)
            call realloc(q_id, vmax, keepexisting=.true., fill=0)
            do iv = 2, vmax
               do ivar = 1, ncptr%nVars
                   if (strcmpi(ncptr%variable_names(ivar), elmnames(iv))) then
                      exit
                   end if
               end do
               q_id(iv) = ivar
            end do
         end if
      else
         call set_EC_Message("ec_netcdf_timeseries::ecNetCDFScan: Quantity '"//trim(quantity)//"' not found in file '"//trim(ncptr%ncfilename)//"'.")
         q_id(1) = -1
      end if

      if (q_id(1) <= 0) then
         return
      end if
      ierr = nf90_Inquire_Variable(ncptr%ncid, q_id(1), ndims=n_dims)
      if (ierr /= NF90_NOERR) return
      if (.not. allocated(dimids)) then
         allocate (dimids(n_dims), stat=ierr)
         if (ierr /= 0) then
            return
         end if
         ierr = nf90_Inquire_Variable(ncptr%ncid, q_id(1), dimids=dimids)
         if (ierr /= NF90_NOERR) then
            return
         end if
      else
         allocate (dimids_check(n_dims), stat=ierr)
         if (ierr /= 0) then
            return
         end if
         ierr = nf90_Inquire_Variable(ncptr%ncid, q_id(1), dimids=dimids_check)
         if (ierr /= NF90_NOERR) then
            return
         end if
         if (.not. (all(dimids == dimids_check) .and. n_dims == size(dimids))) then
            ! sanity check: all elements should have the same dimensions vector
            return ! unsuccessfully
         end if
      end if
      if (.not. ecNetCDFFindStationCoordinate(ncptr, q_id(1), dimids, station_id)) then
         return
      end if
      if (present(station_varid)) then
         station_varid = station_id
      end if
      do itim = 1, size(ncptr%station_ids(station_id)%values)
         if (strcmpi(ncptr%station_ids(station_id)%values(itim), location)) then
            l_id = itim
            exit
         end if
      end do
      if (l_id <= 0) then
         return
      end if
      !  TODO: Retrieve relevant variable attributes and store them in the bc-instance this netcdf is connected to

      if (present(vectormax)) then
         vectormax = vmax
      end if
      success = .true.
   end function ecNetCDFScan

   ! =======================================================================
   !> Read timeseries values using the time coordinate selected for the BC block.
   function ecNetCDFGetTimeseriesValue(ncptr, q_id, l_id, dims, timelevel, nctime, ncvalue, buffer,func, time_var_id) result(success)
      logical :: success
      type(tEcNetCDF), pointer, intent(inout) :: ncptr
      integer, dimension(:), intent(in) :: q_id
      integer, intent(in) :: l_id
      integer, dimension(:), intent(in) :: dims
      integer, intent(in) :: timelevel
      real(dp), dimension(:), intent(out) :: nctime
      real(dp), dimension(:), intent(out) :: ncvalue
      real(dp), dimension(:), intent(inout), allocatable :: buffer
      integer, intent(in) :: func !< should be a BC_FUNC_* enum value that specifies the type of timeseries
      integer, intent(in) :: time_var_id !< Time coordinate variable for the requested quantity

      integer :: vectormax, iv, il, ierr

      success = .false.
      vectormax = size(q_id)
      ! Use func in stead of number of layers      
      ! if (ncptr%nLayer < 0)  then ! no 3rd dimension, get single data value, maybe should be <=0
      if (func == BC_FUNC_TSERIES) then
         do iv = 1, vectormax
            ierr = nf90_get_var(ncptr%ncid, q_id(iv), ncvalue(iv:iv), (/l_id, timelevel/), (/1, 1/))
            if (ierr /= NF90_NOERR) return
         end do
      else ! yes 3rd dimension, get a rank-1 vector, num. of layers
         call realloc(buffer, ncptr%nLayer)
         do iv = 1, vectormax
            ierr = nf90_get_var(ncptr%ncid, q_id(iv), buffer(1:ncptr%nLayer), (/1, l_id, timelevel/), (/ncptr%nLayer, 1, 1/))
            if (ierr /= NF90_NOERR) return
            do il = 1, ncptr%nLayer
               ncvalue(iv + (il - 1) * vectormax) = buffer(il) ! interleaving three quantities from netCDF into one array
            end do
         end do
      end if

      ierr = nf90_get_var(ncptr%ncid, time_var_id, nctime(1:1), (/timelevel/), (/1/)) ! get one single time value
      if (ierr /= NF90_NOERR) return
      success = .true.
   end function ecNetCDFGetTimeseriesValue

   ! =======================================================================
   !> Scan netcdf instance for a specific quantity name and location label
   !> Retrieve an arbitrary attrib from the variable's metadata (returns attribute string)
   function ecNetCDFGetAttrib(ncptr, q_id, attribute_name, attribute_value) result(success)
      logical :: success
      type(tEcNetCDF), pointer, intent(inout) :: ncptr
      integer, intent(in) :: q_id
      character(len=*), intent(in) :: attribute_name
      character(len=*), intent(out) :: attribute_value

      integer :: ierr

      success = .false.
      ierr = nf90_get_att(ncptr%ncid, q_id, trim(attribute_name), attribute_value)
      if (ierr /= NF90_NOERR) return
      success = .true.
   end function ecNetCDFGetAttrib

end module m_ec_netcdf_timeseries
