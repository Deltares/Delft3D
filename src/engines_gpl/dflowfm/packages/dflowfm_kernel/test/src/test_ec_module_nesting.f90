module test_ec_module_nesting
   use assertions_gtest
   use m_file_helpers, only: create_file
   use m_netcdf_helpers, only: create_netcdf_from_cdl
   use m_teardown_helpers, only: t_teardown
   use precision, only: dp
   use timespace_parameters, only: OPERAND_OVERRIDE, POLY_TIM, WEIGHTFACTORS
   implicit none(type, external)
   private

   character(len=*), parameter :: PLI_FILENAME = 'boundary_l2.pli'
   character(len=*), parameter :: NC_FILENAME = 'boundary_his.nc'
   integer, parameter :: CDL_LINE_LENGTH = 160
   integer, parameter :: REFERENCE_DATE = 20010101
   real(dp), parameter :: SLOPE = -0.002_dp
   real(dp), parameter :: INTERCEPT = 0.4_dp

contains

subroutine create_waterlevel_netcdf_time2()
      logical :: success

      call create_netcdf_from_cdl( &
         NC_FILENAME, &
         [character(len=CDL_LINE_LENGTH) :: &
            'netcdf boundary_l2 {', &
            'dimensions:', &
            '    time = UNLIMITED ;', &
            '    time2 = 2 ;', &
            '    two = 2 ;', &
            '    name_len = 256 ;', &
            '    station = 3 ;', &
            '    station_geom_nNodes = 3 ;', &
            'variables:', &
            '    double time(time) ;', &
            '        time:standard_name = "time" ;', &
            '        time:units = "seconds since 2001-01-01 00:00:00 +00:00" ;', &
            '        time:bounds = "time_bds" ;', &
            '    double time2(time2) ;', &
            '        time2:standard_name = "time" ;', &
            '        time2:units = "seconds since 2001-01-01 00:00:00 +00:00" ;', &
            '        time2:bounds = "time_bds" ;', &
            '    double time_bds(time, two) ;', &
            '        time_bds:long_name = "Time interval for each point in time." ;', &
            '        time_bds:units = "seconds since 2001-01-01 00:00:00 +00:00" ;', &
            '        time_bds:standard_name = "time" ;', &
            '    double timestep(time) ;', &
            '        timestep:long_name = "latest computational timestep size in each output interval" ;', &
            '        timestep:units = "s" ;', &
            '    char station_name(station, name_len) ;', &
            '        station_name:long_name = "name of observation station" ;', &
            '        station_name:cf_role = "timeseries_id" ;', &
            '    int station_geom ;', &
            '        station_geom:geometry_type = "point" ;', &
            '        station_geom:node_count = "station_geom_node_count" ;', &
            '        station_geom:node_coordinates = "station_geom_node_coordx station_geom_node_coordy" ;', &
            '    int station_geom_node_count(station) ;', &
            '        station_geom_node_count:long_name = "Count of nodes per observation station" ;', &
            '    double station_geom_node_coordx(station_geom_nNodes) ;', &
            '        station_geom_node_coordx:long_name = "x-coordinate of observation station" ;', &
            '        station_geom_node_coordx:units = "m" ;', &
            '        station_geom_node_coordx:standard_name = "projection_x_coordinate" ;', &
            '        station_geom_node_coordx:axis = "X" ;', &
            '    double station_geom_node_coordy(station_geom_nNodes) ;', &
            '        station_geom_node_coordy:long_name = "y-coordinate of observation station" ;', &
            '        station_geom_node_coordy:units = "m" ;', &
            '        station_geom_node_coordy:standard_name = "projection_y_coordinate" ;', &
            '        station_geom_node_coordy:axis = "Y" ;', &
            '    char station_id(station, name_len) ;', &
            '        station_id:long_name = "id of station" ;', &
            '        station_id:cf_role = "timeseries_id" ;', &
            '    double station_x_coordinate(station) ;', &
            '        station_x_coordinate:long_name = "x-coordinate" ;', &
            '        station_x_coordinate:units = "m" ;', &
            '        station_x_coordinate:standard_name = "projection_x_coordinate" ;', &
            '    double station_y_coordinate(station) ;', &
            '        station_y_coordinate:long_name = "y-coordinate" ;', &
            '        station_y_coordinate:units = "m" ;', &
            '        station_y_coordinate:standard_name = "projection_y_coordinate" ;', &
            '    int projected_coordinate_system ;', &
            '        projected_coordinate_system:grid_mapping_name = "stereographic" ;', &
            '    double waterlevel(time2, station) ;', &
            '        waterlevel:long_name = "waterlevel" ;', &
            '        waterlevel:units = "m" ;', &
            '        waterlevel:coordinates = "station_x_coordinate station_y_coordinate station_name" ;', &
            '        waterlevel:_FillValue = -999.0 ;', &
            '        waterlevel:standard_name = "sea_surface_height" ;', &
            '        waterlevel:cell_methods = "time: point" ;', &
            '        waterlevel:geometry = "station_geom" ;', &
            '        waterlevel:grid_mapping = "projected_coordinate_system" ;', &
            '', &
            '// global attributes:', &
            '        :Conventions = "CF-1.8" ;', &
            'data:', &
            '    time = 5, 7, 10 ;', &
            '    time2 = 0, 5, 10 ;', &
            '    station_name = "left_0001", "left_0002", "left_0003" ;', &
            '    station_geom_node_count = 1, 1, 1 ;', &
            '    station_geom_node_coordx = 101, 101, 101 ;', &
            '    station_geom_node_coordy = 250, 320, 350 ;', &
            '    station_id = "left_0001", "left_0002", "left_0003" ;', &
            '    station_x_coordinate = 101, 101, 101 ;', &
            '    station_y_coordinate = 250, 320, 350 ;', &
            '    waterlevel = 0, 0, 0, -0.1, -0.24, -0.3, -0.1, -0.24, -0.3 ;', &
            '}' &
         ], success)
      call f90_expect_true(success, 'could not generate waterlevel NetCDF fixture with ncgen')
   end subroutine create_waterlevel_netcdf_time2

subroutine create_waterlevel_netcdf()
      logical :: success

      call create_netcdf_from_cdl( &
         NC_FILENAME, &
         [character(len=CDL_LINE_LENGTH) :: &
            'netcdf boundary_l2 {', &
            'dimensions:', &
            '    time = UNLIMITED ;', &
            '    time2 = 2 ;', &
            '    two = 2 ;', &
            '    name_len = 256 ;', &
            '    station = 3 ;', &
            '    station_geom_nNodes = 3 ;', &
            'variables:', &
            '    double time(time) ;', &
            '        time:standard_name = "time" ;', &
            '        time:units = "seconds since 2001-01-01 00:00:00 +00:00" ;', &
            '        time:bounds = "time_bds" ;', &
            '    double time2(time2) ;', &
            '        time2:standard_name = "time" ;', &
            '        time2:units = "seconds since 2001-01-01 00:00:00 +00:00" ;', &
            '        time2:bounds = "time_bds" ;', &
            '    double time_bds(time, two) ;', &
            '        time_bds:long_name = "Time interval for each point in time." ;', &
            '        time_bds:units = "seconds since 2001-01-01 00:00:00 +00:00" ;', &
            '        time_bds:standard_name = "time" ;', &
            '    double timestep(time) ;', &
            '        timestep:long_name = "latest computational timestep size in each output interval" ;', &
            '        timestep:units = "s" ;', &
            '    char station_name(station, name_len) ;', &
            '        station_name:long_name = "name of observation station" ;', &
            '        station_name:cf_role = "timeseries_id" ;', &
            '    int station_geom ;', &
            '        station_geom:geometry_type = "point" ;', &
            '        station_geom:node_count = "station_geom_node_count" ;', &
            '        station_geom:node_coordinates = "station_geom_node_coordx station_geom_node_coordy" ;', &
            '    int station_geom_node_count(station) ;', &
            '        station_geom_node_count:long_name = "Count of nodes per observation station" ;', &
            '    double station_geom_node_coordx(station_geom_nNodes) ;', &
            '        station_geom_node_coordx:long_name = "x-coordinate of observation station" ;', &
            '        station_geom_node_coordx:units = "m" ;', &
            '        station_geom_node_coordx:standard_name = "projection_x_coordinate" ;', &
            '        station_geom_node_coordx:axis = "X" ;', &
            '    double station_geom_node_coordy(station_geom_nNodes) ;', &
            '        station_geom_node_coordy:long_name = "y-coordinate of observation station" ;', &
            '        station_geom_node_coordy:units = "m" ;', &
            '        station_geom_node_coordy:standard_name = "projection_y_coordinate" ;', &
            '        station_geom_node_coordy:axis = "Y" ;', &
            '    char station_id(station, name_len) ;', &
            '        station_id:long_name = "id of station" ;', &
            '        station_id:cf_role = "timeseries_id" ;', &
            '    double station_x_coordinate(station) ;', &
            '        station_x_coordinate:long_name = "x-coordinate" ;', &
            '        station_x_coordinate:units = "m" ;', &
            '        station_x_coordinate:standard_name = "projection_x_coordinate" ;', &
            '    double station_y_coordinate(station) ;', &
            '        station_y_coordinate:long_name = "y-coordinate" ;', &
            '        station_y_coordinate:units = "m" ;', &
            '        station_y_coordinate:standard_name = "projection_y_coordinate" ;', &
            '    int projected_coordinate_system ;', &
            '        projected_coordinate_system:grid_mapping_name = "stereographic" ;', &
            '    double waterlevel(time, station) ;', &
            '        waterlevel:long_name = "waterlevel" ;', &
            '        waterlevel:units = "m" ;', &
            '        waterlevel:coordinates = "station_x_coordinate station_y_coordinate station_name" ;', &
            '        waterlevel:_FillValue = -999.0 ;', &
            '        waterlevel:standard_name = "sea_surface_height" ;', &
            '        waterlevel:cell_methods = "time: point" ;', &
            '        waterlevel:geometry = "station_geom" ;', &
            '        waterlevel:grid_mapping = "projected_coordinate_system" ;', &
            '', &
            '// global attributes:', &
            '        :Conventions = "CF-1.8" ;', &
            'data:', &
            '    time = 0, 5, 10 ;', &
            '    time2 = 7, 9, 10 ;', &
            '    station_name = "left_0001", "left_0002", "left_0003" ;', &
            '    station_geom_node_count = 1, 1, 1 ;', &
            '    station_geom_node_coordx = 101, 101, 101 ;', &
            '    station_geom_node_coordy = 250, 320, 350 ;', &
            '    station_id = "left_0001", "left_0002", "left_0003" ;', &
            '    station_x_coordinate = 101, 101, 101 ;', &
            '    station_y_coordinate = 250, 320, 350 ;', &
            '    waterlevel = 0, 0, 0, -0.1, -0.24, -0.3, -0.1, -0.24, -0.3 ;', &
            '}' &
         ], success)
      call f90_expect_true(success, 'could not generate waterlevel NetCDF fixture with ncgen')
   end subroutine create_waterlevel_netcdf

      

   !$gtest
   subroutine test_waterlevelbnd_netcdf_interpolates_along_boundary() bind(C)
      use m_ec_module, only: ecFreeInstance
      use m_ec_parameters, only: ec_undef_hp
      use m_flowtimes, only: refdate_mjd, tunit, tzone
      use m_meteo, only: ecInstancePtr, ec_addtimespacerelation, ec_gettimespacevalue, initialize_ec_module, item_waterlevelbnd
      use m_sferic, only: CARTESIAN, jsferic
      use time_module, only: ymd2modified_jul

      integer, parameter :: NUM_TARGETS = 10
      real(dp), parameter :: NODAL_INTERVAL = 21600.0_dp
      real(dp), dimension(NUM_TARGETS) :: xbndz, ybndz, results
      real(dp), dimension(2, NUM_TARGETS) :: xyen
      integer, dimension(NUM_TARGETS) :: kdz
      type(t_teardown) :: teardown
      logical :: success
      integer :: i

      call teardown%install(cleanup)
      success = ymd2modified_jul(REFERENCE_DATE, refdate_mjd)
      call f90_expect_true(success, 'could not convert reference date')
      tzone = 0.0_dp
      jsferic = CARTESIAN

      call initialize_ec_module()
      call create_waterlevel_netcdf()
      call create_file(PLI_FILENAME, [character(len=32) :: &
         'left', &
         '        3 2', &
         '        101         250', &
         '        101         320', &
         '        101         350'])

      do i = 1, NUM_TARGETS
         xbndz(i) = 105.0_dp
         ybndz(i) = 250.0_dp + 10.0_dp * real(i, dp)
      end do
      kdz = 1
      xyen(1, :) = 70.0_dp
      xyen(2, :) = ybndz
      results = 0.0_dp

      success = ec_addtimespacerelation( &
         'waterlevelbnd', xbndz, ybndz, kdz, 1, PLI_FILENAME, &
         POLY_TIM, WEIGHTFACTORS, OPERAND_OVERRIDE, xyen=xyen, forcingfile=NC_FILENAME, dtnodal=NODAL_INTERVAL)
      if (.not. f90_assert_true(success, 'could not register waterlevel boundary forcing')) then
         return
      end if

      success = ec_gettimespacevalue(ecInstancePtr, item_waterlevelbnd, REFERENCE_DATE, tzone, tunit, 5.0_dp, &
                                     target_array=results)
      if (.not. f90_assert_true(success, 'could not evaluate waterlevel boundary forcing')) then
         return
      end if

      call f90_expect_near(results, SLOPE * ybndz + INTERCEPT, 1.0e-5_dp, &
                           'waterlevel interpolation should preserve the linear slope along the boundary')

   contains

      subroutine cleanup()
         if (associated(ecInstancePtr)) then
            call f90_expect_true(ecFreeInstance(ecInstancePtr), 'EC instance cleanup should succeed')
         end if
         refdate_mjd = ec_undef_hp
         tzone = 0.0_dp
         jsferic = CARTESIAN
      end subroutine cleanup

   end subroutine test_waterlevelbnd_netcdf_interpolates_along_boundary

   

   !$gtest
   subroutine test_waterlevelbnd_netcdf_interpolates_along_boundary2() bind(C)
      use m_ec_module, only: ecFreeInstance
      use m_ec_parameters, only: ec_undef_hp
      use m_flowtimes, only: refdate_mjd, tunit, tzone
      use m_meteo, only: ecInstancePtr, ec_addtimespacerelation, ec_gettimespacevalue, initialize_ec_module, item_waterlevelbnd
      use m_sferic, only: CARTESIAN, jsferic
      use time_module, only: ymd2modified_jul

      integer, parameter :: NUM_TARGETS = 10
      real(dp), parameter :: NODAL_INTERVAL = 21600.0_dp
      real(dp), dimension(NUM_TARGETS) :: xbndz, ybndz, results
      real(dp), dimension(2, NUM_TARGETS) :: xyen
      integer, dimension(NUM_TARGETS) :: kdz
      type(t_teardown) :: teardown
      logical :: success
      integer :: i

      call teardown%install(cleanup)
      success = ymd2modified_jul(REFERENCE_DATE, refdate_mjd)
      call f90_expect_true(success, 'could not convert reference date')
      tzone = 0.0_dp
      jsferic = CARTESIAN

      call initialize_ec_module()
      call create_waterlevel_netcdf_time2()
      call create_file(PLI_FILENAME, [character(len=32) :: &
         'left', &
         '        3 2', &
         '        101         250', &
         '        101         320', &
         '        101         350'])

      do i = 1, NUM_TARGETS
         xbndz(i) = 105.0_dp
         ybndz(i) = 250.0_dp + 10.0_dp * real(i, dp)
      end do
      kdz = 1
      xyen(1, :) = 70.0_dp
      xyen(2, :) = ybndz
      results = 0.0_dp

      success = ec_addtimespacerelation( &
         'waterlevelbnd', xbndz, ybndz, kdz, 1, PLI_FILENAME, &
         POLY_TIM, WEIGHTFACTORS, OPERAND_OVERRIDE, xyen=xyen, forcingfile=NC_FILENAME, dtnodal=NODAL_INTERVAL)
      if (.not. f90_assert_true(success, 'could not register waterlevel boundary forcing')) then
         return
      end if

      success = ec_gettimespacevalue(ecInstancePtr, item_waterlevelbnd, REFERENCE_DATE, tzone, tunit, 5.0_dp, &
                                     target_array=results)
      if (.not. f90_assert_true(success, 'could not evaluate waterlevel boundary forcing')) then
         return
      end if

      call f90_expect_near(results, SLOPE * ybndz + INTERCEPT, 1.0e-5_dp, &
                           'waterlevel interpolation should preserve the linear slope along the boundary')

   contains

      subroutine cleanup()
         if (associated(ecInstancePtr)) then
            call f90_expect_true(ecFreeInstance(ecInstancePtr), 'EC instance cleanup should succeed')
         end if
         refdate_mjd = ec_undef_hp
         tzone = 0.0_dp
         jsferic = CARTESIAN
      end subroutine cleanup

   end subroutine test_waterlevelbnd_netcdf_interpolates_along_boundary2

   !$gtest
   subroutine test_waterlevelbnd_netcdf_uses_cf_station_coordinate() bind(C)
      use m_ec_module, only: ecFreeInstance
      use m_ec_parameters, only: ec_undef_hp
      use m_flowtimes, only: refdate_mjd, tunit, tzone
      use m_meteo, only: ecInstancePtr, ec_addtimespacerelation, ec_gettimespacevalue, initialize_ec_module, item_waterlevelbnd
      use m_sferic, only: CARTESIAN, jsferic
      use time_module, only: ymd2modified_jul

      integer, parameter :: NUM_TARGETS = 10
      real(dp), parameter :: NODAL_INTERVAL = 21600.0_dp
      real(dp), dimension(NUM_TARGETS) :: xbndz, ybndz, results
      real(dp), dimension(2, NUM_TARGETS) :: xyen
      integer, dimension(NUM_TARGETS) :: kdz
      type(t_teardown) :: teardown
      logical :: success
      integer :: i

      call teardown%install(cleanup)
      success = ymd2modified_jul(REFERENCE_DATE, refdate_mjd)
      if (.not. f90_assert_true(success, 'could not convert reference date')) then
         return
      end if
      tzone = 0.0_dp
      jsferic = CARTESIAN

      call create_netcdf_from_cdl(NC_FILENAME, [character(len=CDL_LINE_LENGTH) :: &
         'netcdf boundary_l2 {', &
         'dimensions:', &
         '    time = 3 ;', &
         '    boundary_station = 3 ;', &
         '    station = 4 ;', &
         '    name_len = 32 ;', &
         'variables:', &
         '    double time(time) ;', &
         '        time:standard_name = "time" ;', &
         '        time:units = "seconds since 2001-01-01 00:00:00 +00:00" ;', &
         '    char station_id(station, name_len) ;', &
         '        station_id:cf_role = "timeseries_id" ;', &
         '    char boundary_ids(boundary_station, name_len) ;', &
         '        boundary_ids:cf_role = "timeseries_id" ;', &
         '    double station_x(boundary_station) ;', &
         '    double station_y(boundary_station) ;', &
         '    double waterlevel(time, boundary_station) ;', &
         '        waterlevel:standard_name = "sea_surface_height" ;', &
         '        waterlevel:units = "m" ;', &
         '        waterlevel:coordinates = "station_x station_y boundary_ids" ;', &
         'data:', &
         '    time = 0, 5, 10 ;', &
         '    station_id = "left_0003", "left_0002", "left_0001", "other" ;', &
         '    boundary_ids = "left_0001", "left_0002", "left_0003" ;', &
         '    station_x = 101, 101, 101 ;', &
         '    station_y = 250, 320, 350 ;', &
         '    waterlevel = 0, 0, 0, -0.1, -0.24, -0.3, -0.1, -0.24, -0.3 ;', &
         '}' ], success)
      if (.not. f90_assert_true(success, 'could not generate station-coordinate NetCDF fixture')) then
         return
      end if
      call create_file(PLI_FILENAME, [character(len=32) :: &
         'left', &
         '        3 2', &
         '        101         250', &
         '        101         320', &
         '        101         350'])
      call initialize_ec_module()

      do i = 1, NUM_TARGETS
         xbndz(i) = 105.0_dp
         ybndz(i) = 250.0_dp + 10.0_dp * real(i, dp)
      end do
      kdz = 1
      xyen(1, :) = 70.0_dp
      xyen(2, :) = ybndz
      results = 0.0_dp

      success = ec_addtimespacerelation( &
         'waterlevelbnd', xbndz, ybndz, kdz, 1, PLI_FILENAME, &
         POLY_TIM, WEIGHTFACTORS, OPERAND_OVERRIDE, xyen=xyen, forcingfile=NC_FILENAME, dtnodal=NODAL_INTERVAL)
      if (.not. f90_assert_true(success, 'could not register waterlevel boundary forcing')) then
         return
      end if
      success = ec_gettimespacevalue(ecInstancePtr, item_waterlevelbnd, REFERENCE_DATE, tzone, tunit, 5.0_dp, &
                                     target_array=results)
      if (.not. f90_assert_true(success, 'could not evaluate waterlevel boundary forcing')) then
         return
      end if
      call f90_expect_near(results, SLOPE * ybndz + INTERCEPT, 1.0e-5_dp, &
                           'waterlevel should use the station IDs linked through coordinates')

   contains

      subroutine cleanup()
         if (associated(ecInstancePtr)) then
            call f90_expect_true(ecFreeInstance(ecInstancePtr), 'EC instance cleanup should succeed')
         end if
         refdate_mjd = ec_undef_hp
         tzone = 0.0_dp
         jsferic = CARTESIAN
      end subroutine cleanup

   end subroutine test_waterlevelbnd_netcdf_uses_cf_station_coordinate

   !$gtest
   subroutine test_netcdf_station_coordinates_are_per_variable() bind(C)
      call check_station_coordinates(.false.)
   end subroutine test_netcdf_station_coordinates_are_per_variable

   !$gtest
   subroutine test_netcdf_station_coordinate_legacy_fallback() bind(C)
      call check_station_coordinates(.true.)
   end subroutine test_netcdf_station_coordinate_legacy_fallback

   subroutine check_station_coordinates(legacy)
      use m_ec_netcdf_timeseries, only: ecNetCDFInit, ecNetCDFScan
      use m_ec_typedefs, only: tEcNetCDF
      use netcdf, only: nf90_close, nf90_inq_varid, nf90_noerr

      logical, intent(in) :: legacy
      type(tEcNetCDF), pointer :: ncptr
      integer, dimension(:), allocatable :: q_id, dimids
      character(len=32) :: first_ids, coordinates_attribute
      integer :: iostat, location_id, station_varid, expected_varid, ierr, close_status
      logical :: success, opened

      nullify(ncptr)
      opened = .false.
      checks: block
      if (legacy) then
         first_ids = 'station_id'
         coordinates_attribute = ''
      else
         first_ids = 'first_ids'
         coordinates_attribute = 'a:coordinates = "first_ids" ;'
      end if
      call create_netcdf_from_cdl(NC_FILENAME, [character(len=CDL_LINE_LENGTH) :: &
         'netcdf stations {', &
         'dimensions: time = 2 ; first = 2 ; second = 3 ; name_len = 16 ;', &
         'variables:', &
         '    double time(time) ;', &
         '    char '//trim(first_ids)//'(first, name_len) ;', &
         '        '//trim(first_ids)//':cf_role = "timeseries_id" ;', &
         '    char second_ids(second, name_len) ;', &
         '        second_ids:cf_role = "timeseries_id" ;', &
         '    double a(time, first) ;', &
         trim(coordinates_attribute), &
         '    double b(time, second) ;', &
         '        b:coordinates = "second_ids" ;', &
         'data:', &
         '    '//trim(first_ids)//' = "target", "other" ;', &
         '    second_ids = "other", "other2", "target" ;', &
         '}' ], success)
      if (.not. f90_assert_true(success, 'could not generate station-coordinate fixture')) then
         exit checks
      end if
      allocate(ncptr)
      success = ecNetCDFInit(NC_FILENAME, ncptr, iostat)
      if (.not. f90_assert_true(success, 'could not initialize NetCDF without a global station selection')) then
         exit checks
      end if
      opened = .true.
      allocate(q_id(1))

      success = ecNetCDFScan(ncptr, 'a', 'target', q_id, location_id, dimids, station_varid=station_varid)
      if (.not. f90_assert_true(success, 'could not find the first station')) then
         exit checks
      end if
      expected_varid = -1
      ierr = nf90_inq_varid(ncptr%ncid, trim(first_ids), expected_varid)
      call f90_expect_true(ierr == nf90_noerr .and. station_varid == expected_varid .and. location_id == 1, &
                           'first variable should use its own station IDs')

      success = ecNetCDFScan(ncptr, 'b', 'target', q_id, location_id, dimids, station_varid=station_varid)
      if (.not. f90_assert_true(success, 'could not find the second station')) then
         exit checks
      end if
      expected_varid = -1
      ierr = nf90_inq_varid(ncptr%ncid, 'second_ids', expected_varid)
      call f90_expect_true(ierr == nf90_noerr .and. station_varid == expected_varid .and. location_id == 3, &
                           'second variable should use its own station IDs')
      end block checks
      if (opened) then
         close_status = nf90_close(ncptr%ncid)
         call f90_expect_true(close_status == nf90_noerr, 'could not close NetCDF fixture')
      end if
      if (associated(ncptr)) then
         deallocate(ncptr)
      end if

   end subroutine check_station_coordinates

end module test_ec_module_nesting
