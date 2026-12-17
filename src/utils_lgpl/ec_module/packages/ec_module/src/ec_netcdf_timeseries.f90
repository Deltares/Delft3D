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
      if (allocated(netcdf%tsid)) then
         deallocate (netcdf%tsid)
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
   function ecNetCDFInit(ncname, ncptr, iostat) result(success)
      logical :: success
      logical :: station_id_found
      logical :: time_found
      character(len=*), intent(in) :: ncname
      type(tEcNetCDF), pointer, intent(inout) :: ncptr
      integer, optional, intent(out) :: iostat

      character(len=nf90_max_name) :: name
      character(len=:), allocatable :: positive, zunits
      integer :: i_dim, n_dims, iVars, iTims, nVars, nTims, nGlobalAtts, unlimdimid, ierr
      integer :: tslen
      integer :: dimids_tsid(2)
      integer, dimension(:), allocatable :: layer_ids
      integer :: len_vectordef
      logical :: isVector
      integer, dimension(:, :), allocatable :: var_dimids
      integer, dimension(:), allocatable :: var_ndims

      success = .false.
      station_id_found = .false.
      time_found = .false.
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
                  
         ! Check for important var: was it the stations?
         if (strcmpi(ncptr%variable_names(iVars),'station_id') .or. strcmpi(ncptr%variable_names(iVars),'location') ) then        
            ! Compose an index timeseries id's 
            ierr = nf90_inquire_variable(ncptr%ncid, iVars, dimids=dimids_tsid)
            if (ierr /= NF90_NOERR) then
               return
            end if
            tslen = ncptr%dimlen(dimids_tsid(1)) ! timeseries ID length
            nTims = ncptr%dimlen(dimids_tsid(2)) ! number of timeseries IDs
            ncptr%nTims = nTims
            allocate (ncptr%tsid(nTims), stat=ierr)
            if (ierr /= 0) then
               return
            end if
            tslen = min(tslen, len(ncptr%tsid(1)))
            ncptr%tsid = ''
            do iTims = 1, nTims
               ierr = nf90_get_var(ncptr%ncid, iVars, ncptr%tsid(iTims), (/1, iTims/), (/tslen, 1/))
               if (ierr /= NF90_NOERR) then
                  return
               end if
               call replace_char(ncptr%tsid(iTims), 0, 32) ! Replace NULL char by whitespace: iachar(' ') == 32
            end do
            ncptr%tsidvarid = iVars ! For convenience also store the Station ID explicitly
            ncptr%tsiddimid = dimids_tsid(2) ! For convenience also store the Station's dimension ID explicitly
            station_id_found = .true.
         end if

     ! Check for important var: was it the crossections? (for nesting of discharge bnds)
         if (strcmpi(ncptr%variable_names(iVars),'cross_section_name') ) then        
            ! Compose an index timeseries id's 
            ierr = nf90_inquire_variable(ncptr%ncid, iVars, dimids=dimids_tsid)
            if (ierr /= NF90_NOERR) return
            tslen = ncptr%dimlen(dimids_tsid(1)) ! timeseries ID length
            nTims = ncptr%dimlen(dimids_tsid(2)) ! number of timeseries IDs
         
            allocate (ncptr%tsid_q(nTims), stat=ierr)
            if (ierr /= 0) return
            tslen = min(tslen, len(ncptr%tsid_q(1)))
            ncptr%tsid_q = ''
            do iTims = 1, nTims
               ierr = nf90_get_var(ncptr%ncid, iVars, ncptr%tsid_q(iTims), (/1, iTims/), (/tslen, 1/))
               if (ierr /= NF90_NOERR) return
               call replace_char(ncptr%tsid_q(iTims), 0, 32) ! Replace NULL char by whitespace: iachar(' ') == 32
            end do
            ncptr%tsid_qdimid = dimids_tsid(2)
            station_id_found = .true.
         end if

         ! Check for important var: was it time?
         if (strcmpi(ncptr%variable_names(iVars),'time')) then 
               ierr = nf90_get_att(ncptr%ncid, iVars, 'units', ncptr%timeunit) ! Store the unit string of the time variable
               if (ierr /= NF90_NOERR) then
                  return
               end if
               ncptr%timevarid = iVars ! For convenience also store the ID explicitly
               ncptr%timedimid = var_dimids(1, iVars)
               time_found = .true.
         end if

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
               layer_ids = var_dimids(:ncptr%variable_ndims(ncptr%vertical_coordinate_id), ncptr%vertical_coordinate_id)
               layer_ids = pack(layer_ids, layer_ids /= ncptr%timedimid .and. layer_ids /= ncptr%tsiddimid)
               if (size(layer_ids) /= 1) then
                  call set_ec_message("Cannot identify the vertical dimension in "//trim(ncptr%ncfilename)//".")
                  return
               end if
               ncptr%layerdimid = layer_ids(1)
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

      if (station_id_found .and. time_found) then
         success = .true.
      end if
   end function ecNetCDFInit

   ! =======================================================================
   !> Scan netcdf instance for a specific quantity name and location label
   function ecNetCDFScan(ncptr, quantity, location, q_id, l_id, dimension_indices, vectormax) result(success)
      logical :: success
      type(tEcNetCDF), pointer, intent(inout) :: ncptr
      character(len=*), intent(in) :: quantity
      character(len=*), intent(in) :: location
      integer, dimension(:), allocatable, intent(out) :: q_id
      integer, intent(out) :: l_id
      type(tEcNCDimensionIndices), dimension(:), allocatable, intent(out) :: dimension_indices !< Layout per component.
      integer, intent(out), optional :: vectormax

      integer :: rank, expected_rank
      integer :: ivar, iv
      integer :: ierr, vmax
      integer :: no_stat_crs, location_dimid
      character(len=30), dimension(:), allocatable :: elmnames
      character(len=:) , dimension(:), allocatable :: name_stat_crs
      integer, dimension(:), allocatable :: dimids_check
      character(len=NF90_MAX_NAME) :: variable_name
      character(len=:), allocatable :: variable_context
      integer, dimension(:), allocatable :: dimids
      character(len=NF90_MAX_NAME), dimension(:), allocatable :: ncstdnames !< list with standard names to be filled
      character(len=NF90_MAX_NAME), dimension(:), allocatable :: ncvarnames !< list with variable names to be filled
      character(len=NF90_MAX_NAME), dimension(:), allocatable :: ncstdnames_fallback !< list with fallback standard names to be filled

      success = .false.
      vmax = 1

      ! Distinguish between stations and crossections 
      ivar = find_candidates_in_targets(ncptr%variable_names, [quantity])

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

      l_id = -1
      if (ivar < 1) then
         call set_EC_Message("ec_netcdf_timeseries::ecNetCDFScan: Quantity '"//trim(quantity)//"' not found in file '"//trim(ncptr%ncfilename)//"'.")
         return
      end if

      if (.not. strcmpi(quantity, 'DISCHARGEBND') .and. &
          .not. strcmpi(ncptr%variable_names(ivar), 'CROSS_SECTION_DISCHARGE')) then
         ! Stations, waterlevels, salinity etc
         no_stat_crs  = size(ncptr%tsid)
         allocate(character(len=len(ncptr%tsid(1))):: name_stat_crs(1:no_stat_crs))
         name_stat_crs = ncptr%tsid
         location_dimid = ncptr%tsiddimid
      else
         no_stat_crs  = size(ncptr%tsid_q)
         allocate(character(len=len(ncptr%tsid_q(1))):: name_stat_crs(1:no_stat_crs))
         name_stat_crs = ncptr%tsid_q
         location_dimid = ncptr%tsid_qdimid
      end if

      l_id = find_candidates_in_targets(name_stat_crs, [location])
      deallocate(name_stat_crs)
      if (l_id < 1) then
         return
      end if

      if (allocated(ncptr%vector_definitions(ivar)%s)) then
         call strsplit(ncptr%vector_definitions(ivar)%s, 1, elmnames, 1, sep=",")
         vmax = size(elmnames)
      end if
      allocate (q_id(vmax), dimension_indices(vmax))
      expected_rank = ncptr%variable_ndims(ivar)
      do iv = 1, vmax
         if (iv > 1) then
            ivar = find_candidates_in_targets(ncptr%variable_names, elmnames(iv:iv))
            if (ivar < 1) then
               call set_ec_message("Missing timeseries variable '"//trim(elmnames(iv))//"' in "//trim(ncptr%ncfilename)//".")
               return
            end if
         end if
         ierr = ecSupportNCInquireVariable(ncptr%ncid, ivar, variable_name, dimids)
         if (.not. ecSupportNetcdfCheckError(ierr, "inquiring timeseries variable", ncptr%ncfilename)) then
            return
         end if
         q_id(iv) = ivar
         dimension_indices(iv) = tEcNCDimensionIndices(station_index=findloc(dimids, location_dimid, dim=1), &
                                                      time_index=findloc(dimids, ncptr%timedimid, dim=1), &
                                                      layer_index=findloc(dimids, ncptr%layerdimid, dim=1))
         rank = size(dimids)
         variable_context = "Timeseries variable '"//trim(variable_name)//"' in '"//trim(ncptr%ncfilename)//"' "
         if (dimension_indices(iv)%station_index == 0) then
            call set_ec_message(variable_context//"is missing the station dimension.")
            return
         else if (dimension_indices(iv)%time_index == 0) then
            call set_ec_message(variable_context//"is missing the time dimension.")
            return
         else if (rank < 2 .or. rank > 3) then
            call set_ec_message(variable_context//"must have two or three dimensions.")
            return
         else if (rank == 3 .and. dimension_indices(iv)%layer_index == 0) then
            call set_ec_message(variable_context//"has three dimensions but is missing the layer dimension.")
            return
         else if (rank == 2 .and. dimension_indices(iv)%layer_index > 0) then
            call set_ec_message(variable_context//"has an unexpected layer dimension.")
            return
         else if (rank /= expected_rank) then
            call set_ec_message(variable_context//"has an inconsistent rank definition.")
            return
         end if
      end do
      !  TODO: Retrieve relevant variable attributes and store them in the bc-instance this netcdf is connected to

      if (present(vectormax)) then
         vectormax = vmax
      end if
      success = .true.
   end function ecNetCDFScan

   ! =======================================================================
   !> Read a NetCDF timeseries value or profile using per-variable axis positions.
   function ecNetCDFGetTimeseriesValue(ncptr, q_id, l_id, dimension_indices, timelevel, nctime, ncvalue, buffer, func) result(success)
      logical :: success
      type(tEcNetCDF), pointer, intent(inout) :: ncptr
      integer, dimension(:), intent(in) :: q_id
      integer, intent(in) :: l_id
      type(tEcNCDimensionIndices), dimension(:), intent(in) :: dimension_indices !< Layout per component.
      integer, intent(in) :: timelevel
      real(dp), dimension(:), intent(out) :: nctime
      real(dp), dimension(:), intent(out) :: ncvalue
      real(dp), dimension(:), intent(inout), allocatable :: buffer
      integer, intent(in) :: func !< should be a BC_FUNC_* enum value that specifies the type of timeseries

      integer :: vectormax, iv, il, ierr
      integer, dimension(3) :: start, counts

      success = .false.
      vectormax = size(q_id)
      if (func == BC_FUNC_TIM3D) then
         call realloc(buffer, ncptr%nLayer)
      end if
      do iv = 1, vectormax
         start = 1
         counts = 1
         start(dimension_indices(iv)%station_index) = l_id
         start(dimension_indices(iv)%time_index) = timelevel
         if (func == BC_FUNC_TSERIES) then
            ierr = nf90_get_var(ncptr%ncid, q_id(iv), ncvalue(iv:iv), start(:2), counts(:2))
         else
            counts(dimension_indices(iv)%layer_index) = ncptr%nLayer
            ierr = nf90_get_var(ncptr%ncid, q_id(iv), buffer, start, counts)
         end if
         if (.not. ecSupportNetcdfCheckError(ierr, "reading timeseries variable", ncptr%ncfilename)) then
            return
         end if
         if (func == BC_FUNC_TIM3D) then
            do il = 1, ncptr%nLayer
               ncvalue(iv + (il - 1) * vectormax) = buffer(il) ! interleaving three quantities from netCDF into one array
            end do
         end if
      end do

      ierr = nf90_get_var(ncptr%ncid, ncptr%timevarid, nctime(1:1), (/timelevel/), (/1/)) ! get one single time value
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
