module test_init_spatial_fields_integration
   use m_message_helpers, only: t_abort_threshold_guard
   use assertions_gtest
   use iso_c_utils, only: cstr
   use fm_external_forcings, only: init_spatial_fields
   use m_meteo, only: initialize_ec_module, jarain
   use m_wind, only: air_pressure, rain
   use m_cell_geometry, only: xz, yz, ndx
   use m_flowgeom, only: kcs, ndxi
   use m_file_helpers, only: create_file
   use m_netcdf_helpers, only: create_netcdf_from_cdl
   use precision_basics, only: dp
   use messagehandling, only: LEVEL_FATAL
   use tree_data_types, only: tree_data
   use tree_structures, only: tree_create, tree_destroy
   use properties, only: prop_file
   use m_alloc, only: realloc, deallocate_if_allocated

   implicit none(type, external)

   character(len=*), parameter :: EXT_FILENAME = "test_spatial.ext"
   character(len=*), parameter :: BC_FILENAME = "test_rain.bc"
   character(len=*), parameter :: BASE_DIR = "."
   integer, parameter :: CDL_LEN = 100 !< Length of the lines of CDL in the NetCDF fixtures.
   integer, parameter :: NUM_SCALAR_METEO_CASES = 16
   character(len=32), dimension(NUM_SCALAR_METEO_CASES), parameter :: SCALAR_METEO_QUANTITIES = [character(len=32) :: &
                                                                                                 'airdensity', 'airpressure', 'airtemperature', 'cloudiness', 'dewpoint', 'humidity', &
                                                                                                 'latentheatflux', 'longwaveradiation', 'netsolarradiation', 'solarradiation', &
                                                                                                 'sensibleheatflux', 'stressx', 'stressy', 'windx', 'windy', 'seasurfacetemperature']
   character(len=48), dimension(NUM_SCALAR_METEO_CASES), parameter :: SCALAR_METEO_VARIABLES = [character(len=48) :: &
                                                                                                'p140209', 'msl', 't2m', 'tcc', 'd2m', 'rhum', 'slhf', 'strd', 'ssr', 'ssrd', &
                                                                                                'sshf', 'tauu', 'tauv', 'u10', 'v10', 'sst']
   character(len=64), dimension(NUM_SCALAR_METEO_CASES), parameter :: SCALAR_METEO_STANDARD_NAMES = [character(len=64) :: &
                                                                                                     'air_density', 'air_pressure', 'air_temperature', 'cloud_area_fraction', 'dew_point_temperature', 'relative_humidity', &
                                                                                                     'surface_upward_latent_heat_flux', 'surface_net_downward_longwave_flux', 'surface_net_downward_shortwave_flux', &
                                                                                                     'surface_downwelling_shortwave_flux_in_air', 'surface_upward_sensible_heat_flux', &
                                                                                                     'surface_downward_eastward_stress', 'surface_downward_northward_stress', 'eastward_wind', 'northward_wind', 'sea_surface_temperature']
   real(dp), dimension(NUM_SCALAR_METEO_CASES), parameter :: SCALAR_METEO_VALUES = [ &
                                                             1.2_dp, 101325.0_dp, 20.0_dp, 0.4_dp, 10.0_dp, 60.0_dp, 120.0_dp, 80.0_dp, 200.0_dp, 250.0_dp, &
                                                             50.0_dp, 0.1_dp, 0.2_dp, 3.0_dp, 4.0_dp, 15.0_dp]

contains

   !> Set up a minimal 1-cell s-point grid so that get_location_target_properties
   !! and construct_mask do not dereference unallocated arrays.
   subroutine setup_minimal_grid()
      call setup_minimal_grid_with_points(1)
   end subroutine setup_minimal_grid

   subroutine teardown_minimal_grid()
      ndx = 0
      ndxi = 0
      call deallocate_if_allocated(xz)
      call deallocate_if_allocated(yz)
      call deallocate_if_allocated(kcs)
      call deallocate_if_allocated(rain)
      call deallocate_if_allocated(air_pressure)
   end subroutine teardown_minimal_grid

   !> Parse a mini ext-file containing a single [Spatial] block and return
   !! a pointer to that block's tree node. The caller must call tree_destroy(bnd_ptr).
   subroutine parse_spatial_block(file_name, bnd_ptr, block_ptr)
      character(len=*), intent(in) :: file_name
      type(tree_data), pointer, intent(out) :: bnd_ptr
      type(tree_data), pointer, intent(out) :: block_ptr
      integer :: istat

      call tree_create(file_name, bnd_ptr)
      call prop_file('ini', file_name, bnd_ptr, istat)
      block_ptr => bnd_ptr%child_nodes(1)%node_ptr
   end subroutine parse_spatial_block

   subroutine setup_minimal_grid_with_points(npoints)
      integer, intent(in) :: npoints

      ndx = npoints
      ndxi = npoints
      call realloc(xz, npoints, fill=0.0_dp, keepExisting=.false.)
      call realloc(yz, npoints, fill=0.0_dp, keepExisting=.false.)
      call realloc(kcs, npoints, fill=1, keepExisting=.false.)
   end subroutine setup_minimal_grid_with_points

   subroutine create_scalar_netcdf(file_name)
      character(len=*), intent(in) :: file_name

      logical :: success

      call create_netcdf_from_cdl( &
         file_name, &
         [character(len=CDL_LEN) :: &
            'netcdf scalar_timeseries {', &
            'dimensions:', &
            '    time = 2 ;', &
            'variables:', &
            '    double time(time) ;', &
            '        time:standard_name = "time" ;', &
            '        time:units = "seconds since 2000-01-01 00:00:00" ;', &
            '    double ssrd(time) ;', &
            '        ssrd:standard_name = "surface_downwelling_shortwave_flux_in_air" ;', &
            '        ssrd:units = "W m-2" ;', &
            'data:', &
            '    time = 0, 100 ;', &
            '    ssrd = 100, 300 ;', &
            '}' &
         ], success)
      call f90_expect_true(success, 'Could not create the NetCDF fixture '//file_name)
   end subroutine create_scalar_netcdf

   !> Create a gridded field with one or two snapshots, or no time axis, for initialization tests.
   subroutine create_initial_gridded_netcdf(file_name, variable_name, standard_name, unit, with_time, snapshot_count)
      use netcdf

      character(len=*), intent(in) :: file_name !< NetCDF fixture path.
      character(len=*), intent(in) :: variable_name !< Name of the data variable.
      character(len=*), intent(in), optional :: standard_name !< CF standard name for the data variable.
      character(len=*), intent(in), optional :: unit !< Data units; defaults to meters.
      logical, intent(in), optional :: with_time !< Include a time axis; defaults to true.
      integer, intent(in), optional :: snapshot_count !< Number of snapshots, one or two; defaults to two.
      integer :: ncid, x_dimid, y_dimid, time_dimid
      integer :: x_varid, y_varid, time_varid, field_varid
      integer :: num_snapshots
      real(dp), dimension(2, 2, 2) :: values
      logical :: has_time

      has_time = .true.
      if (present(with_time)) then
         has_time = with_time
      end if
      num_snapshots = 2
      if (present(snapshot_count)) then
         num_snapshots = snapshot_count
      end if
      values(:, :, 1) = reshape([1.0_dp, 3.0_dp, 5.0_dp, 7.0_dp], [2, 2])
      values(:, :, 2) = values(:, :, 1) + 10.0_dp
      call define_initial_grid(file_name, has_time, num_snapshots, ncid, &
                               x_dimid, y_dimid, time_dimid, x_varid, y_varid, time_varid)
      if (has_time) then
         call check_netcdf(nf90_def_var(ncid, variable_name, NF90_DOUBLE, [x_dimid, y_dimid, time_dimid], field_varid))
      else
         call check_netcdf(nf90_def_var(ncid, variable_name, NF90_DOUBLE, [x_dimid, y_dimid], field_varid))
      end if
      if (present(standard_name)) then
         call check_netcdf(nf90_put_att(ncid, field_varid, 'standard_name', standard_name))
      else if (variable_name == 'secchi_depth') then
         call check_netcdf(nf90_put_att(ncid, field_varid, 'standard_name', 'secchi_depth'))
      end if
      if (present(unit)) then
         call check_netcdf(nf90_put_att(ncid, field_varid, 'units', unit))
      else
         call check_netcdf(nf90_put_att(ncid, field_varid, 'units', 'm'))
      end if
      call check_netcdf(nf90_put_att(ncid, field_varid, 'coordinates', 'x y'))
      call check_netcdf(nf90_enddef(ncid))
      call write_initial_grid_coordinates(ncid, x_varid, y_varid, time_varid, num_snapshots)
      if (has_time) then
         call check_netcdf(nf90_put_var(ncid, field_varid, values(:, :, 1:num_snapshots)))
      else
         call check_netcdf(nf90_put_var(ncid, field_varid, values(:, :, 1)))
      end if
      call check_netcdf(nf90_close(ncid))
   end subroutine create_initial_gridded_netcdf

   subroutine define_initial_grid(file_name, has_time, num_snapshots, ncid, &
                                  x_dimid, y_dimid, time_dimid, x_varid, y_varid, time_varid)
      use netcdf

      character(len=*), intent(in) :: file_name
      logical, intent(in) :: has_time
      integer, intent(in) :: num_snapshots
      integer, intent(out) :: ncid
      integer, intent(out) :: x_dimid
      integer, intent(out) :: y_dimid
      integer, intent(out) :: time_dimid
      integer, intent(out) :: x_varid
      integer, intent(out) :: y_varid
      integer, intent(out) :: time_varid

      call check_netcdf(nf90_create(file_name, NF90_CLOBBER, ncid))
      call check_netcdf(nf90_def_dim(ncid, 'x', 2, x_dimid))
      call check_netcdf(nf90_def_dim(ncid, 'y', 2, y_dimid))
      time_dimid = -1
      time_varid = -1
      if (has_time) then
         call check_netcdf(nf90_def_dim(ncid, 'time', num_snapshots, time_dimid))
      end if
      call check_netcdf(nf90_def_var(ncid, 'x', NF90_DOUBLE, [x_dimid], x_varid))
      call check_netcdf(nf90_put_att(ncid, x_varid, 'standard_name', 'projection_x_coordinate'))
      call check_netcdf(nf90_put_att(ncid, x_varid, 'units', 'm'))
      call check_netcdf(nf90_def_var(ncid, 'y', NF90_DOUBLE, [y_dimid], y_varid))
      call check_netcdf(nf90_put_att(ncid, y_varid, 'standard_name', 'projection_y_coordinate'))
      call check_netcdf(nf90_put_att(ncid, y_varid, 'units', 'm'))
      if (has_time) then
         call check_netcdf(nf90_def_var(ncid, 'time', NF90_DOUBLE, [time_dimid], time_varid))
         call check_netcdf(nf90_put_att(ncid, time_varid, 'standard_name', 'time'))
         call check_netcdf(nf90_put_att(ncid, time_varid, 'units', 'seconds since 2000-01-01 00:00:00'))
      end if
   end subroutine define_initial_grid

   subroutine write_initial_grid_coordinates(ncid, x_varid, y_varid, time_varid, num_snapshots)
      use netcdf

      integer, intent(in) :: ncid
      integer, intent(in) :: x_varid
      integer, intent(in) :: y_varid
      integer, intent(in) :: time_varid
      integer, intent(in) :: num_snapshots
      real(dp), dimension(2), parameter :: TIMES = [0.0_dp, 100.0_dp]

      call check_netcdf(nf90_put_var(ncid, x_varid, [-1.0_dp, 1.0_dp]))
      call check_netcdf(nf90_put_var(ncid, y_varid, [-1.0_dp, 1.0_dp]))
      if (time_varid > 0) then
         call check_netcdf(nf90_put_var(ncid, time_varid, TIMES(1:num_snapshots)))
      end if
   end subroutine write_initial_grid_coordinates

   logical function create_layered_salinity_netcdf(file_name, snapshot_count, field_dimensions, field_values) result(success)
      character(len=*), intent(in) :: file_name
      integer, intent(in) :: snapshot_count
      character(len=*), intent(in) :: field_dimensions
      character(len=*), intent(in) :: field_values
      character(len=:), dimension(:), allocatable :: cdl
      character(len=16) :: time_dimension
      integer :: line_length
      logical :: generated

      line_length = max(CDL_LEN, len('Field = ;') + len(field_values))
      cdl = [character(len=line_length) :: 'netcdf layered_salinity {', 'dimensions:', 'x = 2;', 'y = 2;', 'depth = 2;']
      if (snapshot_count > 0) then
         write (time_dimension, '(a,i0,a)') 'time = ', snapshot_count, ';'
         cdl = [character(len=line_length) :: cdl, time_dimension]
      end if
      if (index(field_dimensions, 'member') > 0) then
         cdl = [character(len=line_length) :: cdl, 'member = 2;']
      end if
      cdl = [character(len=line_length) :: cdl, 'variables:', &
             'double x(x);', 'x:standard_name = "projection_x_coordinate";', 'x:units = "m";', &
             'double y(y);', 'y:standard_name = "projection_y_coordinate";', 'y:units = "m";', &
             'double depth(depth);', 'depth:standard_name = "depth";', 'depth:axis = "Z";', &
             'depth:positive = "down";', 'depth:units = "m";']
      if (snapshot_count > 0) then
         cdl = [character(len=line_length) :: cdl, 'double time(time);', 'time:standard_name = "time";', &
                'time:units = "seconds since 2000-01-01 00:00:00";']
      end if
      cdl = [character(len=line_length) :: cdl, 'double Field('//field_dimensions//');', &
             'Field:units = "m";', 'Field:coordinates = "x y";', &
             'data:', 'x = -1, 1;', 'y = -1, 1;', 'depth = 3, 1;']
      select case (snapshot_count)
      case (1)
         cdl = [character(len=line_length) :: cdl, 'time = 0;']
      case (2)
         cdl = [character(len=line_length) :: cdl, 'time = 0, 100;']
      end select
      cdl = [character(len=line_length) :: cdl, 'Field = '//field_values//';', '}']

      call create_netcdf_from_cdl(file_name, cdl, generated)
      success = f90_assert_true(generated, 'Could not create the NetCDF fixture '//file_name)
   end function create_layered_salinity_netcdf

   subroutine check_netcdf(status)
      use netcdf, only: NF90_NOERR, nf90_strerror

      integer, intent(in) :: status

      if (status /= NF90_NOERR) error stop nf90_strerror(status)
   end subroutine check_netcdf

   subroutine create_netcdf_timeseries_with_coordinates(file_name)
      character(len=*), intent(in) :: file_name

      logical :: success

      call create_netcdf_from_cdl( &
         file_name, &
         [character(len=CDL_LEN) :: &
            'netcdf located_timeseries {', &
            'dimensions:', &
            '    time = 2 ;', &
            'variables:', &
            '    double time(time) ;', &
            '        time:standard_name = "time" ;', &
            '        time:units = "seconds since 2000-01-01 00:00:00" ;', &
            '    double x(time) ;', &
            '        x:standard_name = "projection_x_coordinate" ;', &
            '    double y(time) ;', &
            '        y:standard_name = "projection_y_coordinate" ;', &
            '    double ssrd(time) ;', &
            '        ssrd:standard_name = "surface_downwelling_shortwave_flux_in_air" ;', &
            '        ssrd:units = "W m-2" ;', &
            '        ssrd:coordinates = "x y" ;', &
            'data:', &
            '    time = 0, 100 ;', &
            '    x = 1, 2 ;', &
            '    y = 3, 4 ;', &
            '    ssrd = 100, 300 ;', &
            '}' &
         ], success)
      call f90_expect_true(success, 'Could not create the NetCDF fixture '//file_name)
   end subroutine create_netcdf_timeseries_with_coordinates

   subroutine create_windxy_netcdf(file_name)
      character(len=*), intent(in) :: file_name

      logical :: success

      call create_netcdf_from_cdl( &
         file_name, &
         [character(len=CDL_LEN) :: &
            'netcdf windxy {', &
            'dimensions:', &
            '    time = 3 ;', &
            'variables:', &
            '    double time(time) ;', &
            '        time:standard_name = "time" ;', &
            '        time:units = "seconds since 2000-01-01 00:00:00" ;', &
            '    double u10(time) ;', &
            '        u10:standard_name = "eastward_wind" ;', &
            '        u10:units = "m s-1" ;', &
            '    double v10(time) ;', &
            '        v10:standard_name = "northward_wind" ;', &
            '        v10:units = "m s-1" ;', &
            '        v10:_FillValue = -999. ;', &
            'data:', &
            '    time = 0, 100, 200 ;', &
            '    u10 = 2, 6, 10 ;', &
            '    v10 = -4, -999, 4 ;', &
            '}' &
         ], success)
      call f90_expect_true(success, 'Could not create the NetCDF fixture '//file_name)
   end subroutine create_windxy_netcdf

   !$gtest
   subroutine test_polygon_preserves_uncovered_values() bind(C)
      use fm_external_forcings_data, only: NTRANSFORMCOEF
      use fm_location_types, only: UNC_LOC_S
      use m_polygon, only: m_polygon_destructor
      use timespace, only: timespaceinitialfield
      use timespace_parameters, only: INSIDE_POLYGON, OPERAND_OVERRIDE

      character(len=*), parameter :: POL_FILE = "test_partial_polygon.pol"
      real(dp), dimension(NTRANSFORMCOEF) :: transformcoef
      real(dp), dimension(2) :: x, y, values
      logical :: success
      integer :: ierr

      call create_file(POL_FILE, [ &
                       "enclosing_first_point", &
                       "5  2", &
                       "-1.0  -1.0", &
                       " 1.0  -1.0", &
                       " 1.0   1.0", &
                       "-1.0   1.0", &
                       "-1.0  -1.0"])
      x = [0.0_dp, 2.0_dp]
      y = [0.0_dp, 2.0_dp]
      values = [7.0_dp, 7.0_dp]
      transformcoef = -999.0_dp
      transformcoef(1) = 4.0_dp
      ierr = m_polygon_destructor()

      success = timespaceinitialfield(x, y, values, size(values), POL_FILE, INSIDE_POLYGON, 4, &
                                      OPERAND_OVERRIDE, transformcoef, UNC_LOC_S)

      call f90_expect_true(success, "polygon initialization should succeed")
      call f90_expect_eq(values(1), 4.0_dp, "the enclosed point should receive the polygon value")
      call f90_expect_eq(values(2), 7.0_dp, "an uncovered point should retain its existing value")
      ierr = m_polygon_destructor()
   end subroutine test_polygon_preserves_uncovered_values

   !$gtest
   subroutine test_legacy_sample_averaging_ignores_duplicates() bind(C)
      use fm_external_forcings_data, only: NTRANSFORMCOEF
      use fm_location_types, only: UNC_LOC_U
      use m_ec_interpolationsettings, only: AVGTP_MEAN
      use m_flowgeom, only: ln, ln2lne
      use m_missing, only: dmiss
      use m_netw, only: xzw, yzw, xk, yk, kn
      use m_polygon, only: m_polygon_destructor
      use m_sferic, only: jsferic
      use timespace, only: timespaceinitialfield
      use timespace_parameters, only: SAMPLES, METHOD_AVERAGING, OPERAND_OVERRIDE

      character(len=*), parameter :: SAMPLE_FILE = 'test_legacy_duplicate_samples.xyz'
      real(dp), dimension(NTRANSFORMCOEF) :: coefficients
      real(dp), dimension(1) :: values
      logical :: success
      integer :: ierr

      call create_file(SAMPLE_FILE, [character(len=32) :: '* XYZ sample comment', '0 0 2', '0 0 -999', '0 1 8', '1 0 5', '0 0 50'])
      ln = reshape([1, 2], [2, 1])
      ln2lne = [1]
      kn = reshape([1, 2, 2], [3, 1])
      xzw = [-2.0_dp, 2.0_dp]
      yzw = [0.0_dp, 0.0_dp]
      xk = [0.0_dp, 0.0_dp]
      yk = [-2.0_dp, 2.0_dp]
      ierr = m_polygon_destructor()
      jsferic = 0
      coefficients = dmiss
      coefficients(4:5) = [real(AVGTP_MEAN, dp), 1.0_dp]
      coefficients(8) = 3.0_dp
      values = 0.0_dp

      success = timespaceinitialfield([0.0_dp], [0.0_dp], values, size(values), SAMPLE_FILE, &
                                      SAMPLES, METHOD_AVERAGING, OPERAND_OVERRIDE, coefficients, UNC_LOC_U)

      call f90_expect_true(success, 'sample initialization should accept a comment line')
      call f90_expect_near(values(1), 5.0_dp, 1.0e-12_dp, 'the first valid sample at each location should contribute to the mean')
      deallocate (ln, ln2lne, kn, xzw, yzw, xk, yk)
   end subroutine test_legacy_sample_averaging_ignores_duplicates

   !$gtest
   subroutine test_legacy_sample_missing_file_fails() bind(C)
      use fm_external_forcings_data, only: NTRANSFORMCOEF
      use fm_location_types, only: UNC_LOC_S
      use m_missing, only: dmiss
      use m_polygon, only: m_polygon_destructor
      use m_sferic, only: jsferic
      use timespace, only: timespaceinitialfield
      use timespace_parameters, only: SAMPLES, METHOD_TRIANGULATION, OPERAND_OVERRIDE

      type(t_abort_threshold_guard) :: abort_threshold
      real(dp), dimension(NTRANSFORMCOEF) :: coefficients
      real(dp), dimension(1) :: values
      logical :: success
      integer :: ierr

      ierr = m_polygon_destructor()
      jsferic = 0
      coefficients = dmiss
      values = 42.0_dp
      call abort_threshold%set(LEVEL_FATAL)

      success = timespaceinitialfield([0.0_dp], [0.0_dp], values, size(values), 'nonexistent_sample_file.xyz', &
                                      SAMPLES, METHOD_TRIANGULATION, OPERAND_OVERRIDE, coefficients, UNC_LOC_S)

      call f90_expect_false(success, 'missing sample file should fail timespaceinitialfield')
      call f90_expect_near(values(1), 42.0_dp, 1.0e-12_dp, 'target value should remain unchanged on failure')
   end subroutine test_legacy_sample_missing_file_fails

   !$gtest
   subroutine test_waqparameter_polygon_preserves_uncovered_values() bind(C)
      use m_flow, only: kmx, ndkx
      use m_polygon, only: m_polygon_destructor
      use processes_input, only: num_spatial_parameters, painp, paname
      use unstruc_inifields, only: register_waq_target

      character(len=*), parameter :: POL_FILE = "test_nonoverlapping_waq_parameter.pol"
      character(len=*), parameter :: EXT_FILE = "test_nonoverlapping_waq_parameter.ext"
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr

      call create_file(POL_FILE, [ &
                       "polygon_away_from_grid", &
                       "5  2", &
                       "9.0   9.0", &
                       "11.0  9.0", &
                       "11.0 11.0", &
                       "9.0  11.0", &
                       "9.0   9.0"])
      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity            = waqparameterSOD", &
                       "    forcingFile         = "//POL_FILE, &
                       "    forcingFileType     = Polygon", &
                       "    interpolationMethod = constant", &
                       "    operand              = override", &
                       "    value                = 4.0"])

      call setup_minimal_grid()
      kmx = 0
      ndkx = ndx
      num_spatial_parameters = 0
      if (allocated(paname)) deallocate (paname)
      if (allocated(painp)) deallocate (painp)
      allocate (paname(0))
      call register_waq_target('waqparameterSOD')
      painp(1, 1) = 2.5_dp
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, "WAQ parameter polygon initialization should succeed")
      call f90_expect_eq(real(painp(1, 1), kind=dp), 2.5_dp, &
                         "an uncovered WAQ parameter cell should retain its existing value")

      num_spatial_parameters = 0
      kmx = 0
      ndkx = 0
      if (allocated(paname)) deallocate (paname)
      if (allocated(painp)) deallocate (painp)
      ierr = m_polygon_destructor()
      call teardown_minimal_grid()
   end subroutine test_waqparameter_polygon_preserves_uncovered_values

   !$gtest
   subroutine test_waqparameter_polygon_populates_3d_layers() bind(C)
      use m_flow, only: kmx, ndkx, kbot, ktop, kmxn, zws
      use m_polygon, only: m_polygon_destructor
      use processes_input, only: num_spatial_parameters, painp, paname
      use unstruc_inifields, only: register_waq_target

      character(len=*), parameter :: POL_FILE = "test_3d_waq_parameter.pol"
      character(len=*), parameter :: EXT_FILE = "test_3d_waq_parameter.ext"
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr

      call create_file(POL_FILE, [ &
                       "polygon_around_grid", &
                       "5  2", &
                       "-1.0  -1.0", &
                       " 1.0  -1.0", &
                       " 1.0   1.0", &
                       "-1.0   1.0", &
                       "-1.0  -1.0"])
      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity            = waqparameterSOD", &
                       "    forcingFile         = "//POL_FILE, &
                       "    forcingFileType     = Polygon", &
                       "    interpolationMethod = constant", &
                       "    operand              = override", &
                       "    value                = 4.0"])

      call setup_minimal_grid()
      kmx = 2
      ndkx = 3
      call realloc(kbot, ndx, fill=2, keepExisting=.false.)
      call realloc(ktop, ndx, fill=2, keepExisting=.false.)
      call realloc(kmxn, ndx, fill=2, keepExisting=.false.)
      call realloc(zws, ndkx, fill=0.0_dp, keepExisting=.false.)
      zws = [-2.0_dp, -1.0_dp, 0.0_dp]
      num_spatial_parameters = 0
      if (allocated(paname)) deallocate (paname)
      if (allocated(painp)) deallocate (painp)
      allocate (paname(0))
      call register_waq_target('waqparameterSOD')
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, "WAQ parameter polygon initialization should succeed")
      call f90_expect_eq(real(painp(1, 1), kind=dp), 4.0_dp, "the 2D representative should receive the polygon value")
      call f90_expect_eq(real(painp(1, 2), kind=dp), 4.0_dp, "the bottom layer should receive the polygon value")
      call f90_expect_eq(real(painp(1, 3), kind=dp), 4.0_dp, &
                         "the inactive layer above the water surface should receive the polygon value")

      num_spatial_parameters = 0
      kmx = 0
      ndkx = 0
      if (allocated(paname)) deallocate (paname)
      if (allocated(painp)) deallocate (painp)
      if (allocated(kbot)) deallocate (kbot)
      if (allocated(ktop)) deallocate (ktop)
      if (allocated(kmxn)) deallocate (kmxn)
      if (allocated(zws)) deallocate (zws)
      ierr = m_polygon_destructor()
      call teardown_minimal_grid()
   end subroutine test_waqparameter_polygon_populates_3d_layers

   !$gtest
   !> Verifies that encoded serial WAQ segment numbers are converted to the local
   !! process-space layer index and copied over each target water column.
   subroutine test_waqsegmentnumber_finalization() bind(C)
      use m_fm_wq_processes, only: kbx, reset_waq_segment_number_indices
      use m_fm_wq_processes_sub, only: finalize_waq_spatial_fields
      use m_flow, only: kbot, ktop, kmx, kmxn, ndkx
      use m_flowgeom, only: ndxi
      use m_alloc, only: realloc
      use m_partitioninfo, only: jampi
      use processes_input, only: num_spatial_parameters, painp, paname
      use unstruc_inifields, only: register_waq_target

      logical :: segment_number_registered

      ndxi = 2
      kmx = 3
      ndkx = 7
      kbx = 3
      jampi = 0
      call realloc(kbot, ndxi, keepExisting=.false.)
      call realloc(ktop, ndxi, keepExisting=.false.)
      call realloc(kmxn, ndxi, keepExisting=.false.)
      kbot = [3, 6]
      ktop = [5, 7]
      kmxn = [3, 2]

      num_spatial_parameters = 0
      if (allocated(paname)) deallocate (paname)
      if (allocated(painp)) deallocate (painp)
      allocate (paname(0))
      call reset_waq_segment_number_indices()
      call register_waq_target('waqsegmentnumberSegment')
      segment_number_registered = allocated(painp) .and. size(painp, 1) == 1
      call f90_expect_true(segment_number_registered, 'WAQ segment-number target should be registered')

      ! Global segment 5 is column 1, layer 3; global segment 4 is column 2, layer 2.
      painp(1, :) = [5.0_dp, 4.0_dp, 5.0_dp, 5.0_dp, 5.0_dp, 4.0_dp, 4.0_dp]
      call finalize_waq_spatial_fields()

      call f90_expect_eq(real(painp(1, 1), kind=dp), 1.0_dp, 'column 1 representative should map to process segment 1')
      call f90_expect_eq(real(painp(1, 3), kind=dp), 1.0_dp, 'column 1 bottom layer should map to process segment 1')
      call f90_expect_eq(real(painp(1, 5), kind=dp), 1.0_dp, 'column 1 top layer should map to process segment 1')
      call f90_expect_eq(real(painp(1, 2), kind=dp), 4.0_dp, 'column 2 representative should map to process segment 4')
      call f90_expect_eq(real(painp(1, 6), kind=dp), 4.0_dp, 'column 2 bottom layer should map to process segment 4')
      call f90_expect_eq(real(painp(1, 7), kind=dp), 4.0_dp, 'column 2 top layer should map to process segment 4')

      ! Layer 4 is outside the configured maximum of three layers.
      painp(1, 1) = 7.0_dp
      painp(1, 3:5) = 7.0_dp
      call finalize_waq_spatial_fields()
      call f90_expect_eq(real(painp(1, 1), kind=dp), -999.0_dp, 'an invalid encoded layer should be marked invalid')
      call f90_expect_eq(real(painp(1, 3), kind=dp), -999.0_dp, 'an invalid encoded layer should fill the complete column')

      num_spatial_parameters = 0
      ndxi = 0
      ndkx = 0
      kmx = 0
      kbx = 0
      jampi = 0
      if (allocated(paname)) deallocate (paname)
      if (allocated(painp)) deallocate (painp)
      if (allocated(kbot)) deallocate (kbot)
      if (allocated(ktop)) deallocate (ktop)
      if (allocated(kmxn)) deallocate (kmxn)
      call reset_waq_segment_number_indices()
   end subroutine test_waqsegmentnumber_finalization

   !$gtest
   !> When no averaging keywords are present, read_averaging_input must return
   !! the documented defaults: type=1 (mean), relSize=-1, numMin=1, percentile=0.
   subroutine test_averaging_params_defaults() bind(C)
      use m_spatial_field, only: t_averaging_input, read_averaging_input
      use tree_data_types, only: tree_data
      use tree_structures, only: tree_create, tree_destroy
      use properties, only: prop_file
      use m_ec_interpolationsettings, only: RCEL_DEFAULT

      type(tree_data), pointer :: tree
      type(t_averaging_input) :: avg
      integer :: istat

      ! ARRANGE: an empty ini block with no averaging keywords.
      call tree_create('empty', tree)

      ! ACT
      call read_averaging_input(tree, avg)
      call tree_destroy(tree)

      ! ASSERT
      call f90_expect_eq(avg%averaging_type, 1, "default averaging_type should be 1 (mean)")
      call f90_expect_eq(avg%rel_size, RCEL_DEFAULT, "default rel_size should be RCEL_DEFAULT (use EC default)")
      call f90_expect_eq(avg%num_min, 1, "default num_min should be 1")
      call f90_expect_eq(avg%percentile, 0.0_dp, "default percentile should be 0")
   end subroutine test_averaging_params_defaults

   !$gtest
   !> averaging_params_to_transformcoef must write the four averaging values
   !! into the correct transformcoef slots (4, 5, 7, 8) without touching others.
   subroutine test_averaging_params_to_transformcoef() bind(C)
      use m_spatial_field, only: t_averaging_input, averaging_params_to_transformcoef
      use fm_external_forcings_data, only: NTRANSFORMCOEF

      type(t_averaging_input) :: avg
      real(dp), dimension(NTRANSFORMCOEF) :: tc

      avg%averaging_type = 4 ! e.g. nearestNb
      avg%rel_size = 2.5_dp
      avg%num_min = 3
      avg%percentile = 50.0_dp

      tc = -999.0_dp
      call averaging_params_to_transformcoef(avg, tc)

      call f90_expect_eq(tc(4), 4.0_dp, "transformcoef(4) should hold averagingType")
      call f90_expect_eq(tc(5), 2.5_dp, "transformcoef(5) should hold relSize")
      call f90_expect_eq(tc(7), 50.0_dp, "transformcoef(7) should hold percentile")
      call f90_expect_eq(tc(8), 3.0_dp, "transformcoef(8) should hold numMin")
      ! Slots not written by the helper must be untouched.
      call f90_expect_eq(tc(1), -999.0_dp, "transformcoef(1) should be untouched")
      call f90_expect_eq(tc(2), -999.0_dp, "transformcoef(2) should be untouched")
   end subroutine test_averaging_params_to_transformcoef

   !$gtest
   !> Verifies that a [Spatial] block with forcingFileType=bcascii sets up the
   !! EC connection via the 'global' location path and activates jarain.
   !! This exercises the bcascii branch inside init_spatial_fields, which passes
   !! 'global' (not the filename) as the location argument to ec_addtimespacerelation.
   !! That branch is never reached from integration tests because they always use
   !! NetCDF meteo files.
   subroutine test_rainfall_bcascii_registers_ec_connection() bind(C)
      use m_meteo, only: initialize_ec_module, jarain, ecInstancePtr
      use m_wind, only: rain, jaqin
      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      ! ARRANGE: Create a bcascii forcing file for rainfall and an ext file that references it.
      call create_file(BC_FILENAME, [ &
                       "[General]", &
                       "    fileVersion           = 1.01", &
                       "    fileType              = boundConds", &
                       "", &
                       "[forcing]", &
                       "    name                  = global", &
                       "    function              = timeseries", &
                       "    timeInterpolation     = linear", &
                       "    quantity              = time", &
                       "    unit                  = seconds since 2000-01-01 00:00:00", &
                       "    quantity              = rainfall", &
                       "    unit                  = mm/day", &
                       "    0    1.0", &
                       "    100  2.0"])

      call create_file(EXT_FILENAME, [ &
                       "[Spatial]", &
                       "    quantity        = rainfall", &
                       "    forcingFile     = "//BC_FILENAME, &
                       "    forcingFileType = bcascii"])

      jarain = 0
      jaqin = 0
      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()
      ! ACT: Parse the block and initialize the spatial fields, which should set up the EC connection and activate jarain.
      call parse_spatial_block(EXT_FILENAME, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILENAME, 'Spatial')
      call tree_destroy(bnd_ptr)
      ! ASSERT: init_spatial_fields should succeed, jarain and jaqin should both be 1, and the EC instance should have at least one registered item.
      call f90_expect_true(success, "init_spatial_fields should succeed for a valid bcascii rainfall block")
      call f90_expect_eq(jarain, 1, "jarain should be 1 after a successful bcascii rainfall EC connection")
      call f90_expect_eq(jaqin, 1, "jaqin should be 1 after a successful bcascii rainfall EC connection")
      call f90_expect_true(ecInstancePtr%nItems > 0, "EC instance should have at least one registered item after init_spatial_fields")
      call teardown_minimal_grid()
   end subroutine test_rainfall_bcascii_registers_ec_connection

   !$gtest
   !> Verifies that a simple recognized scalar can use the generic source-item
   !! connection when its provider-specific source mapping does not support BC.
   subroutine test_airpressure_bcascii_uses_generic_source_fallback() bind(C)
      use m_flowtimes, only: irefdate, tzone, tunit, tstart_user
      use m_meteo, only: ec_gettimespacevalue_by_itemID, ecInstancePtr, item_airpressure

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      real(dp) :: value_at_t0, value_at_t50
      character(len=*), parameter :: AIRPRESSURE_BC = "test_airpressure.bc"
      character(len=*), parameter :: AIRPRESSURE_EXT = "test_airpressure.ext"

      call create_file(AIRPRESSURE_BC, [ &
                       "[General]", &
                       "    fileVersion           = 1.01", &
                       "    fileType              = boundConds", &
                       "", &
                       "[forcing]", &
                       "    name                  = global", &
                       "    function              = timeseries", &
                       "    timeInterpolation     = linear", &
                       "    quantity              = time", &
                       "    unit                  = seconds since 2000-01-01 00:00:00", &
                       "    quantity              = airpressure", &
                       "    unit                  = Pa", &
                       "    0    101325.0", &
                       "    100  101300.0"])

      call create_file(AIRPRESSURE_EXT, [ &
                       "[Spatial]", &
                       "    quantity        = airpressure", &
                       "    forcingFile     = "//AIRPRESSURE_BC, &
                       "    forcingFileType = bcascii"])

      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()

      call parse_spatial_block(AIRPRESSURE_EXT, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, AIRPRESSURE_EXT, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, "init_spatial_fields should use the generic fallback for bcascii airpressure")
      call f90_expect_true(item_airpressure /= -999, "airpressure should have an EC target item")

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_airpressure, irefdate, tzone, tunit, 0.0_dp)
      value_at_t0 = air_pressure(1)
      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_airpressure, irefdate, tzone, tunit, 50.0_dp)
      value_at_t50 = air_pressure(1)

      call f90_expect_near(value_at_t0, 101325.0_dp, 1.0e-6_dp, "airpressure at t=0 should be read from the BC file")
      call f90_expect_near(value_at_t50, 101312.5_dp, 1.0e-6_dp, "airpressure at t=50 should be linearly interpolated")

      call teardown_minimal_grid()
   end subroutine test_airpressure_bcascii_uses_generic_source_fallback

   !$gtest
   !> Verifies that the 'atmosphericpressure' ext alias correctly works with 'airpressure' .bc data.
   subroutine test_atmosphericpressure_alias_works_as_airpressure() bind(C)
      use m_flowtimes, only: irefdate, tzone, tunit, tstart_user
      use m_meteo, only: ec_gettimespacevalue_by_itemID, ecInstancePtr, item_airpressure

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      real(dp) :: value_at_t0, value_at_t50
      character(len=*), parameter :: AIRPRESSURE_BC = "test_airpressure.bc"
      character(len=*), parameter :: AIRPRESSURE_EXT = "test_atmosphericpressure.ext"

      call create_file(AIRPRESSURE_BC, [ &
                       "[General]", &
                       "    fileVersion           = 1.01", &
                       "    fileType              = boundConds", &
                       "", &
                       "[forcing]", &
                       "    name                  = global", &
                       "    function              = timeseries", &
                       "    timeInterpolation     = linear", &
                       "    quantity              = time", &
                       "    unit                  = seconds since 2000-01-01 00:00:00", &
                       "    quantity              = airpressure", &
                       "    unit                  = Pa", &
                       "    0    101325.0", &
                       "    100  101300.0"])

      call create_file(AIRPRESSURE_EXT, [ &
                       "[Spatial]", &
                       "    quantity        = atmosphericpressure", &
                       "    dataFile     = "//AIRPRESSURE_BC, &
                       "    dataFileType = bcascii"])

      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()

      call parse_spatial_block(AIRPRESSURE_EXT, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, AIRPRESSURE_EXT, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, "init_spatial_fields should map atmosphericpressure alias to airpressure")
      call f90_expect_true(item_airpressure /= -999, "atmosphericpressure should have an EC target item")

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_airpressure, irefdate, tzone, tunit, 0.0_dp)
      value_at_t0 = air_pressure(1)
      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_airpressure, irefdate, tzone, tunit, 50.0_dp)
      value_at_t50 = air_pressure(1)

      call f90_expect_near(value_at_t0, 101325.0_dp, 1.0e-6_dp, "atmosphericpressure at t=0 should be read from the BC file")
      call f90_expect_near(value_at_t50, 101312.5_dp, 1.0e-6_dp, "atmosphericpressure at t=50 should be linearly interpolated")

      call teardown_minimal_grid()
   end subroutine test_atmosphericpressure_alias_works_as_airpressure

   !$gtest
   !> Verifies that a [Spatial] block with an unrecognized quantity causes
   !! init_spatial_fields to return .false.. The 'default' branch in
   !! init_spatial_fields emits an error and returns .false..
   subroutine test_unknown_quantity_returns_error() bind(C)
      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      ! ARRANGE: Create an ext file with a spatial block that references a quantity that init_spatial_fields does not recognize.
      call create_file(EXT_FILENAME, [ &
                       "[Spatial]", &
                       "    quantity    = this_quantity_does_not_exist", &
                       "    forcingFile = dummy.nc"])

      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()

      ! ACT: parse the block and initialize the spatial fields.
      call parse_spatial_block(EXT_FILENAME, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILENAME, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT: init_spatial_fields should return .false. because the quantity is not recognized.
      call f90_expect_false(success, "init_spatial_fields should fail for an unrecognized spatial quantity")

      call teardown_minimal_grid()
   end subroutine test_unknown_quantity_returns_error

   !$gtest
   !> Verifies that enable_quantity returns .false. when netsolarradiation has
   !! already been registered. This guard in enable_quantity is only reachable
   !! after a successful EC connection, so integration tests never exercise it.
   subroutine test_solarradiation_conflicts_with_netsolarradiation() bind(C)
      use m_wind, only: net_solar_radiation_available, solar_radiation_available
      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      character(len=*), parameter :: SOLAR_BC = "test_solar.bc"
      character(len=*), parameter :: SOLAR_EXT = "test_solar_conflict.ext"

      ! ARRANGE: Set up a bcascii forcing file for solar radiation and an ext file that references it.
      call create_file(SOLAR_BC, [ &
                       "[General]", &
                       "    fileVersion           = 1.01", &
                       "    fileType              = boundConds", &
                       "", &
                       "[forcing]", &
                       "    name                  = global", &
                       "    function              = timeseries", &
                       "    timeInterpolation     = linear", &
                       "    quantity              = time", &
                       "    unit                  = seconds since 2000-01-01 00:00:00", &
                       "    quantity              = sw_radiation_flux", &
                       "    unit                  = W m-2", &
                       "    0    100.0", &
                       "    100  200.0"])

      call create_file(SOLAR_EXT, [ &
                       "[Spatial]", &
                       "    quantity        = solarradiation", &
                       "    forcingFile     = "//SOLAR_BC, &
                       "    forcingFileType = bcascii"])

      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()
      net_solar_radiation_available = .true.

      ! ACT: Parse block and initialize the spatial fields
      call parse_spatial_block(SOLAR_EXT, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, SOLAR_EXT, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT: init_spatial_fields should fail because solar_radiation_available is .true. and enable_quantity should not allow both to be active.
      call f90_expect_false(success, "init_spatial_fields should fail when netsolarradiation is already registered")

      call teardown_minimal_grid()
   end subroutine test_solarradiation_conflicts_with_netsolarradiation

   !$gtest
   !> Verifies that a qext [Spatial] block with forcingFileType=sample populates
   !! the qext array immediately at initialisation (static_field=.true. path).
   !! This is the regression test for the unified EC path introduced in Step 2:
   !! ec_addtimespacerelation + ec_gettimespacevalue_by_itemID replaces the old
   !! init_qext_forcings/timespaceinitialfield call.
   subroutine test_qext_static_field_populated_at_init() bind(C)
      use m_wind, only: qext, jaQext
      use m_flowtimes, only: irefdate, tzone, tunit, tstart_user
      use m_polygon, only: m_polygon_destructor
      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      character(len=*), parameter :: SAMPLE_FILE = "test_qext.xyz"
      character(len=*), parameter :: QEXT_EXT = "test_qext.ext"
      integer ierr

      ! ARRANGE: one sample point exactly at the single grid cell (0,0) with value 1.5.
      call create_file(SAMPLE_FILE, ["-1.0 -1.0  1.5", &
                                     " 1.0 -1.0  1.5", &
                                     " 0.0  1.0  1.5"])

      call create_file(QEXT_EXT, [ &
                       "[Spatial]", &
                       "    quantity        = qext", &
                       "    forcingFile     = "//SAMPLE_FILE, &
                       "    forcingFileType = sample", &
                       "    averagingType   = 5"]) ! 4 = nearestNb; works for a single sample point

      jaQext = 1
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      ! ACT
      call parse_spatial_block(QEXT_EXT, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, QEXT_EXT, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for a valid qext sample block")
      if (.not. f90_assert_true(allocated(qext), "qext array should be allocated after init")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(qext) > 0, "qext must not be empty")) then
         call cleanup()
         return
      end if
      call f90_expect_near(qext(1), 1.5_dp, 1.0e-6_dp, "qext(1) should match the sample point value")

      call cleanup()

   contains

      subroutine cleanup()
         jaQext = 0
         if (allocated(qext)) then
            deallocate (qext)
         end if
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_qext_static_field_populated_at_init

   !$gtest
   !> Verifies that qext with forcingFileType=bcascii sets up a time-varying EC relation
   !! via the tgt_data1 bypass path (quantity not registered in fm_ext_force_name_to_ec_item).
   !! This proves that user freedom is preserved: qext is not locked to sample files.
   subroutine test_qext_bcascii_registers_ec_connection() bind(C)
      use m_wind, only: qext, jaQext
      use m_flowtimes, only: irefdate, tzone, tunit, tstart_user
      use m_meteo, only: ecInstancePtr, ec_gettimespacevalue_by_itemID
      use m_ec_typedefs, only: tEcItemPtr

      type(t_abort_threshold_guard) :: abort_threshold
      type(tEcItemPtr), dimension(:), pointer :: ecItemsPtr => null()
      integer :: ec_item
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      real(dp) :: value_at_t0, value_at_t50
      character(len=*), parameter :: QEXT_BC = "test_qext_tv.bc"
      character(len=*), parameter :: QEXT_EXT = "test_qext_tv.ext"

      call create_file(QEXT_BC, [ &
                       "[General]", &
                       "    fileVersion = 1.01", &
                       "    fileType    = boundConds", &
                       "", &
                       "[forcing]", &
                       "    name              = global", &
                       "    function          = timeseries", &
                       "    timeInterpolation = linear", &
                       "    quantity          = time", &
                       "    unit              = seconds since 2000-01-01", &
                       "    quantity          = qext", &
                       "    unit              = m3/s", &
                       "    0    1.0", &
                       "    100  3.0"])

      call create_file(QEXT_EXT, [ &
                       "[Spatial]", &
                       "    quantity        = qext", &
                       "    forcingFile     = "//QEXT_BC, &
                       "    forcingFileType = bcascii"])

      jaQext = 1
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()

      ! ACT
      call parse_spatial_block(QEXT_EXT, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, QEXT_EXT, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT: EC relation established
      if (.not. f90_assert_true(success, "init_spatial_fields should succeed for qext bcascii block")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(allocated(qext), "qext should be allocated")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(qext) > 0, "qext must not be empty")) then
         call cleanup()
         return
      end if

      ! Get the qext EC item ID directly from the instance after init
      ec_item = ecInstancePtr%ecItemsPtr(ecInstancePtr%nItems)%ptr%id
      ! ASSERT: values update correctly over time (proves EC relation is live, not one-shot)
      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, ec_item, &
                                               irefdate, tzone, tunit, 0.0_dp)
      value_at_t0 = qext(1)
      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, ec_item, &
                                               irefdate, tzone, tunit, 50.0_dp)
      value_at_t50 = qext(1)

      call f90_expect_near(value_at_t0, 1.0_dp, 1.0e-6_dp, "qext at t=0 should be 1.0")
      call f90_expect_near(value_at_t50, 2.0_dp, 1.0e-6_dp, "qext at t=50 should be 2.0 (linearly interpolated)")

      call cleanup()

   contains

      subroutine cleanup()
         jaQext = 0
         if (allocated(qext)) then
            deallocate (qext)
         end if
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_qext_bcascii_registers_ec_connection

   !$gtest
   subroutine test_solarradiation_scalar_netcdf_broadcast() bind(C)
      use m_meteo, only: ecInstancePtr, ec_gettimespacevalue_by_itemID, initialize_ec_module, item_solar_radiation
      use m_sferic, only: jsferic
      use m_wind, only: solar_radiation, solar_radiation_available
      use m_flowtimes, only: irefdate, tunit, tzone, tstart_user

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_solarradiation_uniform.nc'
      character(len=*), parameter :: EXT_FILE = 'test_solarradiation_uniform.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success

      call create_scalar_netcdf(NC_FILE)
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity        = solarradiation', &
                       '    forcingFile     = '//NC_FILE, &
                       '    forcingFileType = netcdf', &
                       '    operand         = override'])

      call setup_minimal_grid_with_points(2)
      solar_radiation_available = .false.
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, 'scalar NetCDF initialization should succeed')
      call f90_expect_true(item_solar_radiation > 0, 'solar radiation target item should be registered')

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_solar_radiation, &
                                               irefdate, tzone, tunit, 0.0_dp)
      call f90_expect_true(success, 'scalar NetCDF update at t=0 should succeed')
      call f90_expect_near(solar_radiation(1), 100.0_dp, 1.0e-6_dp, 'first target should receive t=0 value')
      call f90_expect_near(solar_radiation(2), 100.0_dp, 1.0e-6_dp, 'second target should receive t=0 value')

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_solar_radiation, &
                                               irefdate, tzone, tunit, 50.0_dp)
      call f90_expect_true(success, 'scalar NetCDF update at t=50 should succeed')
      call f90_expect_near(solar_radiation(1), 200.0_dp, 1.0e-6_dp, 'first target should receive interpolated value')
      call f90_expect_near(solar_radiation(2), 200.0_dp, 1.0e-6_dp, 'second target should receive interpolated value')

      solar_radiation_available = .false.
      if (allocated(solar_radiation)) deallocate (solar_radiation)
      call teardown_minimal_grid()
   end subroutine test_solarradiation_scalar_netcdf_broadcast

   !$gtest
   subroutine test_solarradiation_netcdf_and_sample() bind(C)
      use dfm_error, only: DFM_NOERR
      use fm_external_forcings, only: init_new
      use m_meteo, only: ecInstancePtr, ec_gettimespacevalue_by_itemID, initialize_ec_module, item_solar_radiation
      use m_sferic, only: jsferic
      use m_wind, only: solar_radiation, solar_radiation_available
      use m_flowtimes, only: irefdate, tunit, tzone, tstart_user
      use m_unstruc_model_data, only: extfile_new_list

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_solarradiation_with_sample.nc'
      character(len=*), parameter :: EXT_FILE = 'test_solarradiation_with_sample.ext'
      character(len=*), parameter :: SAMPLE_FILE = 'test_solarradiation_factor.xyz'
      integer :: iresult
      logical :: success

      call create_scalar_netcdf(NC_FILE)
      call create_file(SAMPLE_FILE, [character(len=32) :: '-1 -1 0.5', '1 -1 0.5', '0 1 0.5'])
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity        = solarradiation', &
                       '    forcingFile     = '//NC_FILE, &
                       '    forcingFileType = netcdf', &
                       '    operand         = override', &
                       '[Spatial]', &
                       '    quantity        = solarradiation', &
                       '    forcingFile     = '//SAMPLE_FILE, &
                       '    forcingFileType = sample', &
                       '    operand         = multiply'])

      call setup_minimal_grid()
      solar_radiation_available = .false.
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      extfile_new_list = [EXT_FILE]

      iresult = DFM_NOERR
      call init_new(iresult)
      call f90_expect_eq(iresult, DFM_NOERR, 'solar radiation NetCDF and sample inputs should initialize')
      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_solar_radiation, irefdate, tzone, tunit, 50.0_dp)
      call f90_expect_true(success, 'solar radiation update should succeed')
      if (allocated(solar_radiation)) then
         call f90_expect_near(solar_radiation(1), 100.0_dp, 1.0e-6_dp, 'scalar target should receive the sample factor')
      end if
      call deallocate_if_allocated(solar_radiation)
      solar_radiation_available = .false.
      call teardown_minimal_grid()
   end subroutine test_solarradiation_netcdf_and_sample

   !$gtest
   subroutine test_located_timeseries_netcdf_is_not_scalar() bind(C)
      use m_meteo, only: initialize_ec_module
      use m_sferic, only: jsferic
      use m_wind, only: solar_radiation, solar_radiation_available
      use m_flowtimes, only: irefdate, tzone, tstart_user

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_located_timeseries.nc'
      character(len=*), parameter :: EXT_FILE = 'test_located_timeseries.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success

      call create_netcdf_timeseries_with_coordinates(NC_FILE)
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity        = solarradiation', &
                       '    forcingFile     = '//NC_FILE, &
                       '    forcingFileType = netcdf', &
                       '    operand         = override'])

      call setup_minimal_grid()
      solar_radiation_available = .false.
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_false(success, 'time-only data with horizontal coordinates should not be treated as scalar')

      solar_radiation_available = .false.
      if (allocated(solar_radiation)) deallocate (solar_radiation)
      call teardown_minimal_grid()
   end subroutine test_located_timeseries_netcdf_is_not_scalar

   !$gtest
   subroutine test_windxy_scalar_netcdf_override_and_multiply() bind(C)
      character(len=*), parameter :: PREFIX = 'test_windxy_factor_datavalue'
      character(len=*), parameter :: FACTOR_EXT_FILE = PREFIX//'_multiply.ext'

      call create_file(FACTOR_EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity        = windxy', &
                       '    forcingFileType = datavalue', &
                       '    dataValue       = 0.5', &
                       '    operand         = multiply'])
      call setup_windxy_netcdf_factor(PREFIX)
      call check_windxy_netcdf_factor(PREFIX//'.ext', FACTOR_EXT_FILE, [0.5_dp, 0.5_dp, 0.5_dp])
      call teardown_windxy_factor_grid()
   end subroutine test_windxy_scalar_netcdf_override_and_multiply

   !$gtest
   subroutine test_windxy_netcdf_and_sample_triangulation() bind(C)
      character(len=*), parameter :: PREFIX = 'test_windxy_factor_triangulation'
      character(len=*), parameter :: FACTOR_EXT_FILE = PREFIX//'_multiply.ext'

      call create_windxy_sample_factor(PREFIX//'.xyz', FACTOR_EXT_FILE, 'triangulation')
      call setup_windxy_netcdf_factor(PREFIX)
      call check_windxy_netcdf_factor(PREFIX//'.ext', FACTOR_EXT_FILE, [0.5_dp, 0.75_dp, 1.0_dp])
      call teardown_windxy_factor_grid()
   end subroutine test_windxy_netcdf_and_sample_triangulation

   !$gtest
   subroutine test_windxy_netcdf_and_sample_averaging() bind(C)
      use m_flowgeom, only: lnx, xu, ln, ln2lne
      use m_netw, only: xzw, yzw, xk, yk, kn

      character(len=*), parameter :: PREFIX = 'test_windxy_factor_averaging'
      character(len=*), parameter :: FACTOR_EXT_FILE = PREFIX//'_multiply.ext'
      integer :: i

      call create_windxy_sample_factor(PREFIX//'.xyz', FACTOR_EXT_FILE, 'averaging')
      call setup_windxy_netcdf_factor(PREFIX)

      ! Each flow link has a diamond averaging stencil, with its adjacent cell centres to the left and right.
      call realloc(ln, [2, lnx], keepExisting=.false.)
      call realloc(ln2lne, lnx, keepExisting=.false.)
      call realloc(kn, [3, lnx], keepExisting=.false.)
      call realloc(xzw, 2 * lnx, keepExisting=.false.)
      call realloc(yzw, 2 * lnx, fill=0.0_dp, keepExisting=.false.)
      call realloc(xk, 2 * lnx, keepExisting=.false.)
      call realloc(yk, 2 * lnx, keepExisting=.false.)
      do i = 1, lnx
         ln(:, i) = [2 * i - 1, 2 * i]
         ln2lne(i) = i
         kn(:, i) = [2 * i - 1, 2 * i, 2]
         xzw(2*i-1:2*i) = xu(i) + [-2.0_dp, 2.0_dp]
         xk(2*i-1:2*i) = xu(i)
         yk(2*i-1:2*i) = [-2.0_dp, 2.0_dp]
      end do

      call check_windxy_netcdf_factor(PREFIX//'.ext', FACTOR_EXT_FILE, [0.5_dp, 0.75_dp, 1.0_dp])
      call deallocate_if_allocated(ln)
      call deallocate_if_allocated(ln2lne)
      call deallocate_if_allocated(kn)
      call deallocate_if_allocated(xzw)
      call deallocate_if_allocated(yzw)
      call deallocate_if_allocated(xk)
      call deallocate_if_allocated(yk)
      call teardown_windxy_factor_grid()
   end subroutine test_windxy_netcdf_and_sample_averaging

   subroutine create_windxy_sample_factor(sample_file, factor_ext_file, method)
      character(len=*), intent(in) :: sample_file, factor_ext_file, method

      call create_file(sample_file, [character(len=32) :: &
                       '0 0 0.5', '-0.25 -0.5 0.5', '0.25 -0.5 0.5', '0 0.5 0.5', &
                       '10 0 0.75', '9.75 -0.5 0.75', '10.25 -0.5 0.75', '10 0.5 0.75'])
      call create_file(factor_ext_file, [character(len=128) :: &
                       '[Spatial]', &
                       '    quantity            = windxy', &
                       '    forcingFileType     = sample', &
                       '    forcingFile         = '//sample_file, &
                       '    interpolationMethod = '//method, &
                       '    averagingNumMin     = 1', &
                       '    operand             = multiply'])
   end subroutine create_windxy_sample_factor

   subroutine setup_windxy_netcdf_factor(prefix)
      use m_wind, only: wx, wy
      use m_flow, only: wdsu, wdsu_x, wdsu_y
      use m_flowgeom, only: lnx, xu, yu

      character(len=*), intent(in) :: prefix

      call create_windxy_netcdf(prefix//'.nc')
      call create_file(prefix//'.ext', [ &
                       '[Spatial]', &
                       '    quantity        = windxy', &
                       '    forcingFile     = '//prefix//'.nc', &
                       '    forcingFileType = netcdf', &
                       '    operand         = override'])

      call deallocate_if_allocated(wx)
      call deallocate_if_allocated(wy)
      call deallocate_if_allocated(wdsu)
      call deallocate_if_allocated(wdsu_x)
      call deallocate_if_allocated(wdsu_y)
      call setup_minimal_grid_with_points(2)
      lnx = 3
      call realloc(xu, lnx, keepExisting=.false.)
      call realloc(yu, lnx, fill=0.0_dp, keepExisting=.false.)
      xu = [0.0_dp, 10.0_dp, 20.0_dp]
   end subroutine setup_windxy_netcdf_factor

   subroutine check_windxy_netcdf_factor(ext_file, factor_ext_file, factors)
      use dfm_error, only: DFM_NOERR
      use fm_external_forcings, only: init_new
      use m_meteo, only: ecInstancePtr, ec_gettimespacevalue_by_itemID, initialize_ec_module, item_windxy_x
      use m_sferic, only: jsferic
      use m_wind, only: wx, wy
      use m_flowgeom, only: lnx
      use m_flowtimes, only: irefdate, tunit, tzone, tstart_user
      use m_unstruc_model_data, only: extfile_new_list

      character(len=*), intent(in) :: ext_file, factor_ext_file
      real(dp), dimension(:), intent(in) :: factors
      type(t_abort_threshold_guard) :: abort_threshold
      logical :: success
      integer :: iresult, i

      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      extfile_new_list = [character(len=64) :: EXT_FILE, FACTOR_EXT_FILE]

      iresult = DFM_NOERR
      call init_new(iresult)
      call f90_expect_eq(iresult, DFM_NOERR, 'windxy NetCDF and factor inputs should initialize')

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_windxy_x, &
                                               irefdate, tzone, tunit, 0.0_dp)
      call f90_expect_true(success, 'windxy update at t=0 should succeed')
      do i = 1, lnx
         call f90_expect_near(wx(i), 2.0_dp * factors(i), 1.0e-6_dp, 'wind x should use the local factor at t=0')
         call f90_expect_near(wy(i), -4.0_dp * factors(i), 1.0e-6_dp, 'wind y should use the local factor at t=0')
      end do

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_windxy_x, &
                                               irefdate, tzone, tunit, 50.0_dp)
      call f90_expect_true(success, 'windxy update at t=50 should succeed')
      do i = 1, lnx
         call f90_expect_near(wx(i), 4.0_dp * factors(i), 1.0e-6_dp, 'wind x should use the local factor at t=50')
         call f90_expect_near(wy(i), -4.0_dp * factors(i), 1.0e-6_dp, 'wind y should use the local factor at t=50')
      end do

   end subroutine check_windxy_netcdf_factor

   subroutine teardown_windxy_factor_grid()
      use m_wind, only: jawind, wx, wy
      use m_flow, only: wdsu, wdsu_x, wdsu_y
      use m_flowgeom, only: lnx, xu, yu

      jawind = 0
      lnx = 0
      call deallocate_if_allocated(xu)
      call deallocate_if_allocated(yu)
      call deallocate_if_allocated(wx)
      call deallocate_if_allocated(wy)
      call deallocate_if_allocated(wdsu)
      call deallocate_if_allocated(wdsu_x)
      call deallocate_if_allocated(wdsu_y)
      call teardown_minimal_grid()
   end subroutine teardown_windxy_factor_grid

   !$gtest
   subroutine test_scalar_netcdf_target_index_updates_complete_coordinate() bind(C)
      use m_ec_converter, only: ecConverterPerformConversions
      use m_ec_parameters, only: convType_netcdf, EC_OPERAND_REPLACE, elmSetType_cartesian, elmSetType_scalar, &
                                 interpolate_spacetimeSaveWeightFactors
      use m_ec_typedefs, only: tEcConnection, tEcConverter, tEcElementSet, tEcField, tEcItem, tEcItemPtr, tEcQuantity
      use time_class, only: c_time

      type(tEcConnection) :: connection
      type(tEcConverter), target :: converter
      type(tEcItem), target :: source_item, target_item
      type(tEcField), target :: source_t0, source_t1, target_field
      type(tEcQuantity), target :: source_quantity
      type(tEcElementSet), target :: source_element_set, target_element_set
      type(c_time) :: conversion_time
      real(dp), target :: source_value_t0(1), source_value_t1(1), target_values(6)
      logical :: success

      source_value_t0 = 4.0_dp
      source_value_t1 = 4.0_dp
      target_values = 9.0_dp

      source_t0%arr1dPtr => source_value_t0
      source_t0%timesteps = 0.0_dp
      source_t1%arr1dPtr => source_value_t1
      source_t1%timesteps = 100.0_dp
      target_field%arr1dPtr => target_values

      source_element_set%ofType = elmSetType_scalar
      source_element_set%nCoordinates = 0
      target_element_set%ofType = elmSetType_cartesian
      target_element_set%nCoordinates = 2

      source_item%sourceT0FieldPtr => source_t0
      source_item%sourceT1FieldPtr => source_t1
      source_item%quantityPtr => source_quantity
      source_item%elementSetPtr => source_element_set
      target_item%targetFieldPtr => target_field
      target_item%elementSetPtr => target_element_set

      converter%ofType = convType_netcdf
      converter%operandType = EC_OPERAND_REPLACE
      converter%interpolationType = interpolate_spacetimeSaveWeightFactors
      converter%targetIndex = 2

      allocate (connection%sourceItemsPtr(1), connection%targetItemsPtr(1))
      connection%nSourceItems = 1
      connection%nTargetItems = 1
      connection%sourceItemsPtr(1)%ptr => source_item
      connection%targetItemsPtr(1)%ptr => target_item
      connection%converterPtr => converter

      call conversion_time%set(50.0_dp)
      success = ecConverterPerformConversions(connection, conversion_time)

      call f90_expect_true(success, 'indexed scalar conversion should succeed')
      call f90_expect_true(all(target_values(1:3) == 9.0_dp), 'the unselected coordinate should remain unchanged')
      call f90_expect_true(all(target_values(4:6) == 4.0_dp), 'all values of the selected coordinate should be replaced')

      deallocate (connection%sourceItemsPtr, connection%targetItemsPtr)
   end subroutine test_scalar_netcdf_target_index_updates_complete_coordinate

   !$gtest
   !> Verifies that a time-varying WAQ function uses a one-element global target,
   !! matching the dummy target used by the old external-forcings initialization.
   subroutine test_waqfunction_uses_global_ec_target() bind(C)
      use m_flowtimes, only: irefdate, refdate_mjd, tzone, tunit, tstart_user
      use m_meteo, only: ecInstancePtr, ec_gettimespacevalue_by_itemID, item_waqfun
      use processes_input, only: funinp, funame, num_time_functions
      use time_module, only: ymd2modified_jul
      use unstruc_inifields, only: register_waq_target

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      character(len=*), parameter :: WAQ_TIM = "test_waqfunction.tim"
      character(len=*), parameter :: WAQ_EXT = "test_waqfunction.ext"

      call create_file(WAQ_TIM, [ &
                       "0.0    10.0", &
                       "100.0  20.0"])
      call create_file(WAQ_EXT, [ &
                       "[Spatial]", &
                       "    quantity            = waqfunctionTest", &
                       "    forcingFile         = "//WAQ_TIM, &
                       "    forcingFileType     = uniform", &
                       "    interpolationMethod = linearSpaceTime", &
                       "    operand              = override"])

      irefdate = 20000101
      success = ymd2modified_jul(irefdate, refdate_mjd)
      if (.not. f90_assert_true(success, "the test reference date should convert to MJD")) then
         call cleanup()
         return
      end if
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      num_time_functions = 0
      if (allocated(funame)) deallocate (funame)
      if (associated(funinp)) deallocate (funinp)
      allocate (funame(0))
      call register_waq_target('waqfunctionTest')
      call setup_minimal_grid()
      call initialize_ec_module()

      call parse_spatial_block(WAQ_EXT, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, WAQ_EXT, 'Spatial')
      call tree_destroy(bnd_ptr)

      if (.not. f90_assert_true(success, "init_spatial_fields should succeed for a WAQ function")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(allocated(item_waqfun), "item_waqfun should be allocated")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(item_waqfun) > 0, "item_waqfun must not be empty")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(item_waqfun(1) > 0, "the WAQ function EC item should be registered")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(associated(funinp), "WAQ function target storage should be allocated")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(funinp, 1) > 0 .and. size(funinp, 2) > 0, &
                                "WAQ function target storage must not be empty")) then
         call cleanup()
         return
      end if

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_waqfun(1), &
                                               irefdate, tzone, tunit, 0.0_dp)
      call f90_expect_true(success, "the WAQ function should update at t=0")
      call f90_expect_near(funinp(1, 1), 10.0_dp, 1.0e-6_dp, &
                           "the WAQ function value at t=0 should be 10")

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_waqfun(1), &
                                               irefdate, tzone, tunit, 3000.0_dp)
      call f90_expect_true(success, "the WAQ function should update at t=3000 seconds")
      call f90_expect_near(funinp(1, 1), 15.0_dp, 1.0e-6_dp, &
                           "the WAQ function value at 50 minutes should be linearly interpolated")

      call cleanup()

   contains

      subroutine cleanup()
         num_time_functions = 0
         if (allocated(funame)) then
            deallocate (funame)
         end if
         if (associated(funinp)) then
            deallocate (funinp)
         end if
         if (allocated(item_waqfun)) then
            deallocate (item_waqfun)
         end if
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_waqfunction_uses_global_ec_target

   !$gtest
   !> Verifies that the new external-forcings pre-scan registers every WAQ input
   !! type handled by the legacy pre-scan before dependent arrays are sized.
   subroutine test_register_waq_targets() bind(C)
      use m_flow, only: ndkx
      use processes_input, only: painp, paname, num_spatial_parameters, &
                                 funinp, funame, num_time_functions, &
                                 sfuninp, sfunname, num_spatial_time_functions
      use unstruc_inifields, only: register_waq_target

      ndkx = 2
      num_spatial_parameters = 0
      num_time_functions = 0
      num_spatial_time_functions = 0
      if (allocated(paname)) deallocate (paname)
      if (allocated(painp)) deallocate (painp)
      if (allocated(funame)) deallocate (funame)
      if (associated(funinp)) deallocate (funinp)
      if (allocated(sfunname)) deallocate (sfunname)
      if (associated(sfuninp)) deallocate (sfuninp)
      allocate (paname(0))
      allocate (funame(0))
      allocate (sfunname(0))

      call register_waq_target('waqparameterParameter')
      call register_waq_target('waqsegmentnumberSegment')
      call register_waq_target('waqfunctionFunction')
      call register_waq_target('waqsegmentfunctionSegmentFunction')

      if (.not. f90_assert_eq(num_spatial_parameters, 2, "two WAQ spatial parameters should be registered")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(allocated(painp), "WAQ parameter target storage should be allocated")) then
         call cleanup()
         return
      end if
      call f90_expect_streq(cstr(paname(1)), cstr("Parameter"), cstr("the WAQ parameter suffix should be retained"))
      call f90_expect_streq(cstr(paname(2)), cstr("Segment"), cstr("the WAQ segment-number suffix should be retained"))
      call f90_expect_eq(size(painp, 2), ndkx, "spatial parameter storage should cover all WAQ segments")
      if (.not. f90_assert_eq(num_time_functions, 1, "one WAQ function should be registered")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(associated(funinp), "WAQ function target storage should be allocated")) then
         call cleanup()
         return
      end if
      call f90_expect_streq(cstr(funame(1)), cstr("Function"), cstr("the WAQ function suffix should be retained"))
      call f90_expect_eq(size(funinp, 2), 1, "WAQ function storage should contain one global value")
      if (.not. f90_assert_eq(num_spatial_time_functions, 1, "one WAQ segment function should be registered")) then
         call cleanup()
         return
      end if
      call f90_expect_streq(cstr(sfunname(1)), cstr("SegmentFunction"), cstr("the WAQ segment function suffix should be retained"))
      if (.not. f90_assert_true(associated(sfuninp), "WAQ segment function target storage should be allocated")) then
         call cleanup()
         return
      end if
      call f90_expect_eq(size(sfuninp, 1), 1, "target storage should contain one segment function")
      call f90_expect_eq(size(sfuninp, 2), ndkx, "target storage should cover all WAQ segments")

      call cleanup()

   contains

      subroutine cleanup()
         num_spatial_parameters = 0
         num_time_functions = 0
         num_spatial_time_functions = 0
         if (allocated(paname)) then
            deallocate (paname)
         end if
         if (allocated(painp)) then
            deallocate (painp)
         end if
         if (allocated(funame)) then
            deallocate (funame)
         end if
         if (associated(funinp)) then
            deallocate (funinp)
         end if
         if (allocated(sfunname)) then
            deallocate (sfunname)
         end if
         if (associated(sfuninp)) then
            deallocate (sfuninp)
         end if
         ndkx = 0
      end subroutine cleanup
   end subroutine test_register_waq_targets

   !$gtest
   !> Verifies that an initialwaterlevel [Spatial] block populates s1 immediately at
   !! initialisation via the new init_spatial_fields static field path.
   !! This is the regression test proving the quantity was successfully migrated from
   !! initialize_initial_fields to init_spatial_fields.
   subroutine test_initialwaterlevel_static_field_populated_at_init() bind(C)
      use m_flow, only: s1, hs
      use m_flowgeom, only: ndx2D, ndxi, bl
      use m_alloc, only: realloc
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor
      use fm_external_forcings, only: init_spatial_fields

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      character(len=*), parameter :: SAMPLE_FILE = "test_wl.xyz"
      character(len=*), parameter :: EXT_FILE = "test_wl.ext"

      call create_file(SAMPLE_FILE, ["-1.0 -1.0  1.5", &
                                     " 1.0 -1.0  1.5", &
                                     " 0.0  1.0  1.5"])
      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity              = initialwaterlevel", &
                       "    forcingFile           = "//SAMPLE_FILE, &
                       "    forcingFileType       = sample", &
                       "    interpolationMethod   = triangulation"])

      ! ARRANGE

      ndx2D = 0
      call setup_minimal_grid()
      call realloc(bl, ndx, fill=0.0_dp, keepExisting=.false.)
      call realloc(s1, ndx, fill=0.0_dp, keepExisting=.false.)
      call realloc(hs, ndx, fill=0.0_dp, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for initialwaterlevel sample block")
      if (.not. f90_assert_true(allocated(s1), "s1 should be allocated after init")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(s1) > 0, "s1 must not be empty")) then
         call cleanup()
         return
      end if
      call f90_expect_near(s1(1), 1.5_dp, 1.0e-6_dp, "s1(1) should match the sample value")

      call cleanup()

   contains

      subroutine cleanup()
         ndxi = 0
         ndx2D = 0
         if (allocated(bl)) then
            deallocate (bl)
         end if
         if (allocated(s1)) then
            deallocate (s1)
         end if
         if (allocated(hs)) then
            deallocate (hs)
         end if
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_initialwaterlevel_static_field_populated_at_init

   !$gtest
   !> Verifies that a frictioncoefficient [Spatial] block populates frcu immediately at
   !! initialisation via the new init_spatial_fields static field path.
   !! Also proves UNC_LOC_U routing is correct: xu/yu are used as target coordinates.
   subroutine test_frictioncoefficient_static_field_populated_at_init() bind(C)
      use m_flow, only: frcu
      use m_flowgeom, only: ndx2D, ndxi, bl, lnx, xu, yu
      use m_alloc, only: realloc
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor
      use fm_external_forcings, only: init_spatial_fields

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      character(len=*), parameter :: SAMPLE_FILE = "test_fr.xyz"
      character(len=*), parameter :: EXT_FILE = "test_fr.ext"

      call create_file(SAMPLE_FILE, ["-1.0 -1.0  0.02", &
                                     " 1.0 -1.0  0.02", &
                                     " 0.0  1.0  0.02"])
      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity              = frictioncoefficient", &
                       "    forcingFile           = "//SAMPLE_FILE, &
                       "    forcingFileType       = sample", &
                       "    interpolationMethod   = triangulation"])

      ! ARRANGE: s-point grid for kcs/xz/yz plus a single u-point at (0,0)
      call setup_minimal_grid()
      ndxi = ndx
      ndx2D = 0
      lnx = 1
      call realloc(bl, ndx, fill=0.0_dp, keepExisting=.false.)
      if (allocated(xu)) deallocate (xu)
      if (allocated(yu)) deallocate (yu)
      allocate (xu(lnx), yu(lnx))
      call realloc(frcu, ndx, fill=0.0_dp, keepExisting=.false.)
      xu = [0.0_dp]
      yu = [0.0_dp]
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for frictioncoefficient sample block")
      if (.not. f90_assert_true(allocated(frcu), "frcu should be allocated after init")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(frcu) > 0, "frcu must not be empty")) then
         call cleanup()
         return
      end if
      call f90_expect_near(frcu(1), 0.02_dp, 1.0e-6_dp, "frcu(1) should match the sample value")

      call cleanup()

   contains

      subroutine cleanup()
         ndxi = 0
         ndx2D = 0
         lnx = 0
         if (allocated(bl)) then
            deallocate (bl)
         end if
         if (allocated(xu)) then
            deallocate (xu)
         end if
         if (allocated(yu)) then
            deallocate (yu)
         end if
         if (allocated(frcu)) then
            deallocate (frcu)
         end if
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_frictioncoefficient_static_field_populated_at_init

   !$gtest
   subroutine test_datavalue_with_static_input_is_applied_once() bind(C)
      use dfm_error, only: DFM_NOERR
      use fm_external_forcings, only: init_new, set_external_forcings
      use m_flow, only: frcu
      use m_flowgeom, only: ndx2D, bl, lnx, xu, yu
      use m_flowparameters, only: ja_friction_coefficient_time_dependent
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor
      use m_unstruc_model_data, only: extfile_new_list
      use timers, only: timini
      use m_fm_icecover, only: ja_icecover
      use m_flowparameters, only: jatidep

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: SAMPLE_FILE = 'test_static_datavalue_friction.xyz'
      character(len=*), parameter :: EXT_FILE = 'test_static_datavalue_friction.ext'
      integer :: ierr, iresult

      call create_file(SAMPLE_FILE, ['-1.0 -1.0  0.02', &
                                     ' 1.0 -1.0  0.02', &
                                     ' 0.0  1.0  0.02'])
      call create_file(EXT_FILE, [character(len=80) :: &
                                  '[Spatial]', &
                                  '    quantity        = frictioncoefficient', &
                                  '    dataValue       = 0.04', &
                                  '    operand         = override', &
                                  '', &
                                  '[Spatial]', &
                                  '    quantity            = frictioncoefficient', &
                                  '    forcingFile         = '//SAMPLE_FILE, &
                                  '    forcingFileType     = sample', &
                                  '    interpolationMethod = triangulation', &
                                  '    operand             = override'])

      allocate (ja_icecover)
      ja_icecover = 0
      jatidep = 0
      call setup_minimal_grid()
      ndx2D = 0
      lnx = 1
      call realloc(bl, ndx, fill=0.0_dp, keepExisting=.false.)
      call realloc(xu, lnx, fill=0.0_dp, keepExisting=.false.)
      call realloc(yu, lnx, fill=0.0_dp, keepExisting=.false.)
      call realloc(frcu, ndx, fill=0.0_dp, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      ja_friction_coefficient_time_dependent = 0
      call abort_threshold%set(LEVEL_FATAL)
      call timini()
      call initialize_ec_module()
      ierr = m_polygon_destructor()
      extfile_new_list = [EXT_FILE]

      iresult = DFM_NOERR
      call init_new(iresult)

      call f90_expect_eq(iresult, DFM_NOERR, 'combined static friction fields should initialize')
      call f90_expect_eq(ja_friction_coefficient_time_dependent, 0, &
                         'datavalue should remain static when all other inputs are static')
      call f90_expect_near(frcu(1), 0.02_dp, 1.0e-6_dp, &
                           'the later sample field should override the datavalue')

      call set_external_forcings(0.0_dp, .false., iresult)
      call f90_expect_eq(iresult, DFM_NOERR, 'first external forcing update should succeed')
      call f90_expect_near(frcu(1), 0.02_dp, 1.0e-6_dp, &
                           'the first update should not reapply the static datavalue')

      ndx2D = 0
      lnx = 0
      if (allocated(bl)) deallocate (bl)
      if (allocated(xu)) deallocate (xu)
      if (allocated(yu)) deallocate (yu)
      if (allocated(frcu)) deallocate (frcu)
      deallocate (ja_icecover)
      call teardown_minimal_grid()
   end subroutine test_datavalue_with_static_input_is_applied_once

   !$gtest
   !> A static airdensity datavalue must not be reapplied during runtime updates
   !! after a later static field has replaced it.
   subroutine test_airdensity_datavalue_with_static_input_is_applied_once() bind(C)
      use dfm_error, only: DFM_NOERR
      use fm_external_forcings, only: init_new, set_external_forcings
      use m_flowgeom, only: ndx2D
      use m_meteo, only: ja_airdensity, ja_computed_airdensity, item_air_density
      use m_ec_parameters, only: ec_undef_int
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor
      use m_unstruc_model_data, only: extfile_new_list
      use m_wind, only: air_density
      use timers, only: timini
      use m_fm_icecover, only: ja_icecover
      use m_flowparameters, only: jatidep

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: SAMPLE_FILE = 'test_static_datavalue_airdensity.xyz'
      character(len=*), parameter :: EXT_FILE = 'test_static_datavalue_airdensity.ext'
      integer :: ierr, iresult

      call create_file(SAMPLE_FILE, ['-1.0 -1.0  1.0', &
                                     ' 1.0 -1.0  1.0', &
                                     ' 0.0  1.0  1.0'])
      call create_file(EXT_FILE, [character(len=80) :: &
                                  '[Spatial]', &
                                  '    quantity        = airdensity', &
                                  '    dataValue       = 1.2', &
                                  '    operand         = override', &
                                  '', &
                                  '[Spatial]', &
                                  '    quantity            = airdensity', &
                                  '    forcingFile         = '//SAMPLE_FILE, &
                                  '    forcingFileType     = sample', &
                                  '    interpolationMethod = triangulation', &
                                  '    operand             = override'])

      allocate (ja_icecover)
      ja_icecover = 0
      jatidep = 0
      call setup_minimal_grid()
      ndx2D = 0
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      ja_airdensity = 0
      ja_computed_airdensity = 0
      call abort_threshold%set(LEVEL_FATAL)
      call timini()
      call initialize_ec_module()
      ierr = m_polygon_destructor()
      extfile_new_list = [EXT_FILE]

      iresult = DFM_NOERR
      call init_new(iresult)

      call f90_expect_eq(iresult, DFM_NOERR, 'combined static airdensity fields should initialize')
      call f90_expect_eq(ja_airdensity, 1, 'airdensity should be enabled after initialization')
      call f90_expect_eq(item_air_density, ec_undef_int, 'static airdensity should not retain a runtime EC item')
      call f90_expect_near(air_density(1), 1.0_dp, 1.0e-6_dp, &
                           'the later sample field should override the datavalue during initialization')

      call set_external_forcings(0.0_dp, .false., iresult)
      call f90_expect_eq(iresult, DFM_NOERR, 'external forcing update should succeed')
      call f90_expect_near(air_density(1), 1.0_dp, 1.0e-6_dp, &
                           'the runtime update should not reapply the static datavalue')

      ja_airdensity = 0
      ndx2D = 0
      if (allocated(air_density)) deallocate (air_density)
      deallocate (ja_icecover)
      call teardown_minimal_grid()
   end subroutine test_airdensity_datavalue_with_static_input_is_applied_once

   !$gtest
   subroutine test_static_windxy_multiple_targets_reports_error() bind(C)
      use m_flowgeom, only: lnx, xu, yu
      use m_wind, only: wx, wy
      use m_flow, only: wdsu, wdsu_x, wdsu_y

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: SAMPLE_FILE = 'test_unsupported_static_windxy.xyz'
      character(len=*), parameter :: EXT_FILE = 'test_unsupported_static_windxy.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success

      call create_file(SAMPLE_FILE, ['0.0 0.0 1.0'])
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = windxy', &
                       '    forcingFile         = '//SAMPLE_FILE, &
                       '    forcingFileType     = sample', &
                       '    interpolationMethod = triangulation'])

      call setup_minimal_grid()
      lnx = 1
      call realloc(xu, lnx, fill=0.0_dp, keepExisting=.false.)
      call realloc(yu, lnx, fill=0.0_dp, keepExisting=.false.)
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_false(success, 'a static field with multiple mapped targets must fail initialization')

      lnx = 0
      deallocate (xu, yu)
      if (allocated(wx)) deallocate (wx)
      if (allocated(wy)) deallocate (wy)
      if (allocated(wdsu)) deallocate (wdsu)
      if (allocated(wdsu_x)) deallocate (wdsu_x)
      if (allocated(wdsu_y)) deallocate (wdsu_y)
      call teardown_minimal_grid()
   end subroutine test_static_windxy_multiple_targets_reports_error

   !$gtest
   !> A static datavalue base must be reapplied before each dynamic multiplication,
   !! rather than multiplying the previously updated target value cumulatively.
   subroutine test_static_datavalue_dynamic_multiply_resets_base() bind(C)
      use dfm_error, only: DFM_NOERR
      use fm_external_forcings, only: init_new, set_external_forcings
      use m_flow, only: frcu
      use m_flowgeom, only: ndx2D, bl, lnx, xu, yu
      use m_flowparameters, only: ja_friction_coefficient_time_dependent
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor
      use m_unstruc_model_data, only: extfile_new_list
      use timers, only: timini
      use m_fm_icecover, only: ja_icecover
      use m_flowparameters, only: jatidep

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: BC_FILE = 'test_dynamic_friction_multiplier.bc'
      character(len=*), parameter :: EXT_FILE = 'test_static_friction_base.ext'
      integer :: ierr, iresult

      call create_file(BC_FILE, [ &
                       '[General]', &
                       '    fileVersion           = 1.01', &
                       '    fileType              = boundConds', &
                       '', &
                       '[forcing]', &
                       '    name                  = global', &
                       '    function              = timeseries', &
                       '    timeInterpolation     = linear', &
                       '    quantity              = time', &
                       '    unit                  = seconds since 2000-01-01 00:00:00', &
                       '    quantity              = frictioncoefficient', &
                       '    unit                  = 1', &
                       '    0     2.0', &
                       '    60    3.0'])
      call create_file(EXT_FILE, [character(len=80) :: &
                                  '[Spatial]', &
                                  '    quantity        = frictioncoefficient', &
                                  '    dataValue       = 1.0', &
                                  '    operand         = override', &
                                  '', &
                                  '[Spatial]', &
                                  '    quantity        = frictioncoefficient', &
                                  '    forcingFile     = '//BC_FILE, &
                                  '    forcingFileType = bcascii', &
                                  '    operand         = multiply'])

      allocate (ja_icecover)
      ja_icecover = 0
      jatidep = 0
      call setup_minimal_grid()
      ndx2D = 0
      lnx = 1
      call realloc(bl, ndx, fill=0.0_dp, keepExisting=.false.)
      call realloc(xu, lnx, fill=0.0_dp, keepExisting=.false.)
      call realloc(yu, lnx, fill=0.0_dp, keepExisting=.false.)
      call realloc(frcu, ndx, fill=0.0_dp, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      ja_friction_coefficient_time_dependent = 0
      call abort_threshold%set(LEVEL_FATAL)
      call timini()
      call initialize_ec_module()
      ierr = m_polygon_destructor()
      extfile_new_list = [EXT_FILE]

      iresult = DFM_NOERR
      call init_new(iresult)

      call f90_expect_eq(iresult, DFM_NOERR, 'initialization should succeed')
      call f90_expect_eq(ja_friction_coefficient_time_dependent, 1, &
                         'friction coefficient should be marked as time dependent')

      call set_external_forcings(0.0_dp, .false., iresult)
      call f90_expect_eq(iresult, DFM_NOERR, 'first external forcing update should succeed')
      call f90_expect_near(frcu(1), 2.0_dp, 1.0e-6_dp, &
                           'the base should be multiplied by the first time-varying value')

      call set_external_forcings(60.0_dp, .false., iresult)
      call f90_expect_eq(iresult, DFM_NOERR, 'second external forcing update should succeed')
      call f90_expect_near(frcu(1), 3.0_dp, 1.0e-6_dp, &
                           'the second multiplier should apply to the reinitialized base, not the previous result')

      ja_friction_coefficient_time_dependent = 0
      ndx2D = 0
      lnx = 0
      if (allocated(bl)) deallocate (bl)
      if (allocated(xu)) deallocate (xu)
      if (allocated(yu)) deallocate (yu)
      if (allocated(frcu)) deallocate (frcu)
      deallocate (ja_icecover)
      call teardown_minimal_grid()
   end subroutine test_static_datavalue_dynamic_multiply_resets_base

   !$gtest
   subroutine test_standalone_pseudo_air_pressure() bind(C)
      call check_standalone_water_level_forcing('pseudoAirPressure', 'Pa')
   end subroutine test_standalone_pseudo_air_pressure

   !$gtest
   subroutine test_standalone_water_level_correction() bind(C)
      call check_standalone_water_level_forcing('waterLevelCorrection', 'm')
   end subroutine test_standalone_water_level_correction

   subroutine check_standalone_water_level_forcing(quantity, unit)
      use dfm_error, only: DFM_NOERR
      use fm_external_forcings, only: set_external_forcings
      use m_flowparameters, only: jatidep
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_fm_icecover, only: ja_icecover
      use m_wind, only: jawind, air_pressure_available, pseudo_air_pressure, water_level_correction
      use timers, only: timini

      character(len=*), intent(in) :: quantity, unit
      character(len=len(quantity) + 4) :: ext_file
      character(len=len(quantity) + 3) :: bc_file
      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: ext_ptr, block_ptr
      real(dp), dimension(:), pointer :: values
      integer :: iresult
      logical :: initialized

      ext_file = quantity//'.ext'
      bc_file = quantity//'.bc'
      call create_file(bc_file, [character(len=80) :: &
                       '[General]', &
                       'fileVersion = 1.01', &
                       'fileType = boundConds', &
                       '[Forcing]', &
                       'name = global', &
                       'function = timeseries', &
                       'timeInterpolation = linear', &
                       'quantity = time', &
                       'unit = seconds since 2000-01-01 00:00:00', &
                       'quantity = '//quantity, &
                       'unit = '//unit, &
                       '0  0.125', &
                       '60 0.375'])
      call create_file(ext_file, [character(len=80) :: &
                       '[Spatial]', &
                       'quantity = '//quantity, &
                       'forcingFile = '//bc_file, &
                       'forcingFileType = bcascii'])

      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      allocate (ja_icecover, source=0)
      jatidep = 0
      jawind = 0
      air_pressure_available = .false.
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call timini()
      call initialize_ec_module()

      call parse_spatial_block(ext_file, ext_ptr, block_ptr)
      initialized = init_spatial_fields(block_ptr, BASE_DIR, ext_file, 'Spatial')
      call tree_destroy(ext_ptr)
      call f90_expect_true(initialized, quantity//' should initialize')
      if (initialized) then
         if (quantity == 'pseudoAirPressure') then
            values => pseudo_air_pressure
         else
            values => water_level_correction
         end if
         call set_external_forcings(0.0_dp, .false., iresult)
         call f90_expect_eq(iresult, DFM_NOERR, 'first external forcing update should succeed')
         call f90_expect_near(values(1), 0.125_dp, 1.0e-6_dp, quantity//' at the first time')
         call set_external_forcings(60.0_dp, .false., iresult)
         call f90_expect_eq(iresult, DFM_NOERR, 'second external forcing update should succeed')
         call f90_expect_near(values(1), 0.375_dp, 1.0e-6_dp, quantity//' at the second time')
      end if

      deallocate (ja_icecover)
      call teardown_minimal_grid()
   end subroutine check_standalone_water_level_forcing

   !$gtest
   !> Verifies that an initialwaterdepth [Spatial] block fills hs AND derives s1 = bl + hs.
   !! The s1 derivation is post-processing performed by enable_quantity, not by
   !! timespaceinitialfield itself. This proves enable_quantity fires correctly on the
   !! new init_spatial_fields path.
   subroutine test_initialwaterdepth_derives_s1() bind(C)
      use m_flow, only: s1, hs
      use m_flowgeom, only: ndx2D, ndxi, bl
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      character(len=*), parameter :: SAMPLE_FILE = "test_wd.xyz"
      character(len=*), parameter :: EXT_FILE = "test_wd.ext"

      call create_file(SAMPLE_FILE, ["-1.0 -1.0  2.0", &
                                     " 1.0 -1.0  2.0", &
                                     " 0.0  1.0  2.0"])
      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity            = initialwaterdepth", &
                       "    forcingFile         = "//SAMPLE_FILE, &
                       "    forcingFileType     = sample", &
                       "    interpolationMethod = triangulation"])

      ! ARRANGE: bl=0 everywhere, so expected hs=2.0 and s1 = bl + hs = 2.0
      ndx = 1
      ndxi = ndx
      ndx2D = 0
      call realloc(bl, ndx, fill=0.0_dp, keepExisting=.false.)
      call realloc(s1, ndx, fill=0.0_dp, keepExisting=.false.)
      call realloc(hs, ndx, fill=0.0_dp, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for initialwaterdepth")
      call f90_expect_near(hs(1), 2.0_dp, 1.0e-6_dp, &
                           "hs(1) should be filled with the sample value")
      call f90_expect_near(s1(1), 2.0_dp, 1.0e-6_dp, &
                           "s1(1) must equal bl+hs=2.0 via enable_quantity post-processing")

      ndxi = 0
      ndx2D = 0
      if (allocated(bl)) deallocate (bl)
      if (allocated(s1)) deallocate (s1)
      if (allocated(hs)) deallocate (hs)
      call teardown_minimal_grid()
   end subroutine test_initialwaterdepth_derives_s1

   !$gtest
   subroutine test_initial_secchi_netcdf_interpolates_at_start() bind(C)
      use m_heatfluxes, only: spatial_secchi_depth, secchi_depth_is_spatially_varying, secchi_depth_is_time_varying
      use m_meteo, only: item_secchi_depth
      use m_ec_parameters, only: ec_undef_int
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_sferic, only: jsferic

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_initial_secchi_explicit.nc'
      character(len=*), parameter :: EXT_FILE = 'test_initial_secchi_explicit.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success

      call create_initial_gridded_netcdf(NC_FILE, 'custom_secchi')
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = initialSecchiDepth', &
                       '    forcingFile         = '//NC_FILE, &
                       '    forcingFileType     = netcdf', &
                       '    forcingVariableName = custom_secchi', &
                       '    operand             = override'])

      call setup_minimal_grid_with_points(2)
      xz = [0.0_dp, 0.5_dp]
      yz = [0.0_dp, 0.5_dp]
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 50.0_dp
      jsferic = 0
      secchi_depth_is_spatially_varying = .false.
      secchi_depth_is_time_varying = .false.
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, 'initial NetCDF should be evaluated during spatial initialization')
      if (success) then
         call f90_expect_near(spatial_secchi_depth(1), 9.0_dp, 1.0e-6_dp, 'center value should interpolate in space and time')
         call f90_expect_near(spatial_secchi_depth(2), 10.5_dp, 1.0e-6_dp, 'second location should retain spatial variation')
      end if
      call f90_expect_true(secchi_depth_is_spatially_varying, 'initial modifier should preserve base-quantity enablement')
      call f90_expect_false(secchi_depth_is_time_varying, 'source timestamps must not make the initial target dynamic')
      call f90_expect_eq(item_secchi_depth, ec_undef_int, 'one-shot relation must not remain registered for runtime updates')

      secchi_depth_is_spatially_varying = .false.
      secchi_depth_is_time_varying = .false.
      tstart_user = 0.0_dp
      if (allocated(spatial_secchi_depth)) deallocate (spatial_secchi_depth)
      call teardown_minimal_grid()
   end subroutine test_initial_secchi_netcdf_interpolates_at_start

   !$gtest
   subroutine test_initial_waterlevel_timeless_netcdf() bind(C)
      use m_flow, only: s1
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_sferic, only: jsferic

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_initial_waterlevel_timeless.nc'
      character(len=*), parameter :: EXT_FILE = 'test_initial_waterlevel_timeless.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success

      call create_initial_gridded_netcdf(NC_FILE, 'waterlevel', with_time=.false.)
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = initialWaterlevel', &
                       '    forcingFile         = '//NC_FILE, &
                       '    forcingFileType     = netcdf', &
                       '    forcingVariableName = waterlevel', &
                       '    operand             = override'])
      call setup_minimal_grid_with_points(2)
      xz = [0.0_dp, 0.5_dp]
      yz = [0.0_dp, 0.5_dp]
      call realloc(s1, ndx, fill=0.0_dp, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 1000.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, 'timeless initial water level should load through EC')
      if (success) then
         call f90_expect_near(s1(1), 4.0_dp, 1.0e-6_dp, 'timeless field should interpolate at the center')
         call f90_expect_near(s1(2), 5.5_dp, 1.0e-6_dp, 'timeless field should retain spatial variation')
      end if
      tstart_user = 0.0_dp
      if (allocated(s1)) then
         deallocate (s1)
      end if
      call teardown_minimal_grid()
   end subroutine test_initial_waterlevel_timeless_netcdf

   !$gtest
   subroutine test_initial_waterlevel_snapshot_netcdf() bind(C)
      use m_flow, only: s1
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_sferic, only: jsferic

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_initial_waterlevel_single_snapshot.nc'
      character(len=*), parameter :: EXT_FILE = 'test_initial_waterlevel_snapshot_times.ext'
      real(dp), dimension(5), parameter :: START_TIMES = [-100.0_dp, 0.0_dp, 50.0_dp, 100.0_dp, 1000.0_dp]
      type(tree_data), pointer :: bnd_ptr, block_ptr
      integer :: start_index
      logical :: success

      call create_initial_gridded_netcdf(NC_FILE, 'waterlevel', snapshot_count=1)
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = initialWaterlevel', &
                       '    forcingFile         = '//NC_FILE, &
                       '    forcingFileType     = netcdf', &
                       '    forcingVariableName = waterlevel', &
                       '    operand             = override'])

      do start_index = 1, size(START_TIMES)
         call setup_minimal_grid_with_points(2)
         xz = [0.0_dp, 0.5_dp]
         yz = [0.0_dp, 0.5_dp]
         call realloc(s1, ndx, fill=0.0_dp, keepExisting=.false.)
         irefdate = 20000101
         tzone = 0.0_dp
         tstart_user = START_TIMES(start_index)
         jsferic = 0
         call abort_threshold%set(LEVEL_FATAL)
         call initialize_ec_module()

         call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
         success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
         call tree_destroy(bnd_ptr)

         call f90_expect_true(success, 'a single snapshot should initialize at any start time through the ordinary EC path')
         if (success) then
            call f90_expect_near(s1(1), 4.0_dp, 1.0e-6_dp, 'single snapshot should have the same center value at any start time')
            call f90_expect_near(s1(2), 5.5_dp, 1.0e-6_dp, 'single snapshot should retain spatial variation')
         end if

         tstart_user = 0.0_dp
         if (allocated(s1)) then
            deallocate (s1)
         end if
         call teardown_minimal_grid()
      end do
   end subroutine test_initial_waterlevel_snapshot_netcdf

   !$gtest
   subroutine test_secchi_timeless_netcdf_is_constant() bind(C)
      use m_heatfluxes, only: spatial_secchi_depth, secchi_depth_is_spatially_varying, secchi_depth_is_time_varying
      use m_meteo, only: item_secchi_depth, ecInstancePtr, ec_gettimespacevalue_by_itemID
      use m_ec_parameters, only: ec_undef_int
      use m_flowtimes, only: irefdate, tzone, tunit, tstart_user
      use m_sferic, only: jsferic

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_secchi_timeless.nc'
      character(len=*), parameter :: EXT_FILE = 'test_secchi_timeless.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success

      call create_initial_gridded_netcdf(NC_FILE, 'custom_secchi', with_time=.false.)
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = secchiDepth', &
                       '    forcingFile         = '//NC_FILE, &
                       '    forcingFileType     = netcdf', &
                       '    forcingVariableName = custom_secchi', &
                       '    operand             = override'])
      call setup_minimal_grid_with_points(2)
      xz = [0.0_dp, 0.5_dp]
      yz = [0.0_dp, 0.5_dp]
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      jsferic = 0
      secchi_depth_is_spatially_varying = .false.
      secchi_depth_is_time_varying = .false.
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)
      call f90_expect_true(success, 'timeless source should support a dynamic target')
      if (success) then
         success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_secchi_depth, irefdate, tzone, tunit, &
                                                  -100.0_dp, spatial_secchi_depth)
         call f90_expect_true(success, 'timeless source should evaluate before the reference date')
         if (success) then
            call f90_expect_near(spatial_secchi_depth(1), 4.0_dp, 1.0e-6_dp, 'first evaluation should interpolate spatially')
            call f90_expect_near(spatial_secchi_depth(2), 5.5_dp, 1.0e-6_dp, 'first evaluation should retain spatial variation')
         end if
         spatial_secchi_depth = 42.0_dp
         success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_secchi_depth, irefdate, tzone, tunit, &
                                                  1000.0_dp, spatial_secchi_depth)
         call f90_expect_true(success, 'timeless source should evaluate at a later time without advancing records')
         if (success) then
            call f90_expect_near(spatial_secchi_depth(1), 4.0_dp, 1.0e-6_dp, 'later evaluation should restore the same source value')
            call f90_expect_near(spatial_secchi_depth(2), 5.5_dp, 1.0e-6_dp, 'later evaluation should preserve spatial variation')
         end if
      end if
      item_secchi_depth = ec_undef_int
      secchi_depth_is_spatially_varying = .false.
      secchi_depth_is_time_varying = .false.
      if (allocated(spatial_secchi_depth)) then
         deallocate (spatial_secchi_depth)
      end if
      call teardown_minimal_grid()
   end subroutine test_secchi_timeless_netcdf_is_constant

   !$gtest
   subroutine test_netcdf_time_dimension_requires_coordinate() bind(C)
      use netcdf
      use m_flow, only: s1
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_sferic, only: jsferic

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_missing_time_coordinate.nc'
      character(len=*), parameter :: EXT_FILE = 'test_missing_time_coordinate.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      integer :: ncid, time_dimid
      logical :: success

      call create_initial_gridded_netcdf(NC_FILE, 'waterlevel', with_time=.false.)
      call check_netcdf(nf90_open(NC_FILE, NF90_WRITE, ncid))
      call check_netcdf(nf90_redef(ncid))
      call check_netcdf(nf90_def_dim(ncid, 'time', 2, time_dimid))
      call check_netcdf(nf90_close(ncid))
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = initialWaterlevel', &
                       '    forcingFile         = '//NC_FILE, &
                       '    forcingFileType     = netcdf', &
                       '    forcingVariableName = waterlevel'])
      call setup_minimal_grid()
      call realloc(s1, ndx, fill=0.0_dp, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)
      call f90_expect_false(success, 'a declared time dimension without a coordinate must not be treated as timeless')

      if (allocated(s1)) then
         deallocate (s1)
      end if
      call teardown_minimal_grid()
   end subroutine test_netcdf_time_dimension_requires_coordinate

   !$gtest
   subroutine test_initial_secchi_netcdf_is_applied_once() bind(C)
      use dfm_error, only: DFM_NOERR
      use fm_external_forcings, only: init_new, set_external_forcings
      use m_heatfluxes, only: spatial_secchi_depth, secchi_depth_is_spatially_varying, secchi_depth_is_time_varying
      use m_flowgeom, only: ndx2D, bl
      use m_flowparameters, only: jatidep
      use m_fm_icecover, only: ja_icecover
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_unstruc_model_data, only: extfile_new_list
      use m_sferic, only: jsferic
      use timers, only: timini

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_initial_secchi_once.nc'
      character(len=*), parameter :: EXT_FILE = 'test_initial_secchi_once.ext'
      integer :: iresult

      call create_initial_gridded_netcdf(NC_FILE, 'secchi_depth')
      call create_file(EXT_FILE, [character(len=80) :: &
                                  '[Spatial]', &
                                  '    quantity        = secchiDepth', &
                                  '    dataValue       = 2.0', &
                                  '    operand         = override', &
                                  '', &
                                  '[Spatial]', &
                                  '    quantity        = initialSecchiDepth', &
                                  '    forcingFile     = '//NC_FILE, &
                                  '    forcingFileType = netcdf', &
                                  '    operand         = override'])

      call setup_minimal_grid()
      ndx2D = 0
      call realloc(bl, ndx, fill=0.0_dp, keepExisting=.false.)
      allocate (ja_icecover)
      ja_icecover = 0
      jatidep = 0
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 50.0_dp
      jsferic = 0
      secchi_depth_is_spatially_varying = .false.
      secchi_depth_is_time_varying = .false.
      call abort_threshold%set(LEVEL_FATAL)
      call timini()
      call initialize_ec_module()
      extfile_new_list = [EXT_FILE]

      iresult = DFM_NOERR
      call init_new(iresult)
      call f90_expect_eq(iresult, DFM_NOERR, 'initial NetCDF and static dataValue should initialize together')
      call f90_expect_false(secchi_depth_is_time_varying, 'pre-scan must not classify initial NetCDF as dynamic')
      if (iresult == DFM_NOERR) then
         call f90_expect_near(spatial_secchi_depth(1), 9.0_dp, 1.0e-6_dp, 'NetCDF must override the earlier dataValue at initialization')
         spatial_secchi_depth = 42.0_dp
         call set_external_forcings(100.0_dp, .false., iresult)
         call f90_expect_eq(iresult, DFM_NOERR, 'runtime forcing update should succeed')
         call f90_expect_near(spatial_secchi_depth(1), 42.0_dp, 1.0e-6_dp, 'runtime update must preserve subsequent kernel changes')
      end if

      secchi_depth_is_spatially_varying = .false.
      secchi_depth_is_time_varying = .false.
      tstart_user = 0.0_dp
      deallocate (ja_icecover)
      if (allocated(bl)) deallocate (bl)
      if (allocated(spatial_secchi_depth)) deallocate (spatial_secchi_depth)
      call teardown_minimal_grid()
   end subroutine test_initial_secchi_netcdf_is_applied_once

   !$gtest
   subroutine test_initial_temperature_netcdf_interpolates_at_start() bind(C)
      use m_flow, only: tem1, kmx
      use m_flowparameters, only: temperature_model, TEMPERATURE_MODEL_TRANSPORT, initem2D
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_sferic, only: jsferic
      use m_missing, only: dmiss

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_initial_temperature.nc'
      character(len=*), parameter :: EXT_FILE = 'test_initial_temperature.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: saved_temperature_model, saved_initem2D, saved_kmx

      call create_initial_gridded_netcdf(NC_FILE, 'thetao', 'sea_water_potential_temperature', 'degrees_Celsius')
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = initialTemperature', &
                       '    forcingFile         = '//NC_FILE, &
                       '    forcingFileType     = netcdf', &
                       '    forcingVariableName = thetao', &
                       '    operand             = override'])

      saved_temperature_model = temperature_model
      saved_initem2D = initem2D
      saved_kmx = kmx
      call setup_minimal_grid_with_points(2)
      xz = [0.0_dp, 0.5_dp]
      yz = [0.0_dp, 0.5_dp]
      call realloc(tem1, ndx, fill=dmiss, keepExisting=.false.)
      kmx = 0
      temperature_model = TEMPERATURE_MODEL_TRANSPORT
      initem2D = 0
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 50.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, 'initial temperature NetCDF should initialize without nudging')
      call f90_expect_eq(initem2D, 0, 'new-ext temperature initialization must leave the legacy expansion flag clear')
      if (success) then
         call f90_expect_near(tem1(1), 9.0_dp, 1.0e-6_dp, 'temperature should interpolate at simulation start')
         call f90_expect_near(tem1(2), 10.5_dp, 1.0e-6_dp, 'temperature should retain spatial variation')
      end if

      temperature_model = saved_temperature_model
      initem2D = saved_initem2D
      kmx = saved_kmx
      tstart_user = 0.0_dp
      if (allocated(tem1)) deallocate (tem1)
      call teardown_minimal_grid()
   end subroutine test_initial_temperature_netcdf_interpolates_at_start

   !$gtest
   subroutine test_initial_temperature_missing_explicit_variable_succeeds() bind(C)
      use m_flow, only: tem1, kmx
      use m_flowparameters, only: temperature_model, TEMPERATURE_MODEL_TRANSPORT, initem2D
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_sferic, only: jsferic
      use m_missing, only: dmiss
      use m_ec_message, only: clear_ec_message

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_initial_temperature_missing_variable.nc'
      character(len=*), parameter :: EXT_FILE = 'test_initial_temperature_missing_variable.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: saved_temperature_model, saved_initem2D, saved_kmx

      call create_initial_gridded_netcdf(NC_FILE, 'thetao', 'sea_water_potential_temperature', 'degrees_Celsius')
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = initialTemperature', &
                       '    forcingFile         = '//NC_FILE, &
                       '    forcingFileType     = netcdf', &
                       '    forcingVariableName = missing_thetao', &
                       '    operand             = override'])

      saved_temperature_model = temperature_model
      saved_initem2D = initem2D
      saved_kmx = kmx
      call setup_minimal_grid_with_points(2)
      xz = [0.0_dp, 0.5_dp]
      yz = [0.0_dp, 0.5_dp]
      call realloc(tem1, ndx, fill=dmiss, keepExisting=.false.)
      kmx = 0
      temperature_model = TEMPERATURE_MODEL_TRANSPORT
      initem2D = 0
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 50.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call clear_ec_message()
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, 'initial temperature should succeed when the explicitly selected NetCDF variable is absent')
      call f90_expect_eq(initem2D, 0, 'missing new-ext temperature data must not set the legacy expansion flag')

      temperature_model = saved_temperature_model
      initem2D = saved_initem2D
      kmx = saved_kmx
      tstart_user = 0.0_dp
      if (allocated(tem1)) deallocate (tem1)
      call clear_ec_message()
      call teardown_minimal_grid()
   end subroutine test_initial_temperature_missing_explicit_variable_succeeds

   !$gtest
   subroutine test_initial_salinity_netcdf_interpolates_at_start() bind(C)
      use m_flow, only: sa1, kmx
      use m_flowparameters, only: jasal
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_sferic, only: jsferic
      use m_missing, only: dmiss

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), parameter :: NC_FILE = 'test_initial_salinity.nc'
      character(len=*), parameter :: EXT_FILE = 'test_initial_salinity.ext'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: saved_jasal, saved_kmx

      call create_initial_gridded_netcdf(NC_FILE, 'so', 'sea_water_salinity', '1e-3')
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       '    quantity            = initialSalinity', &
                       '    forcingFile         = '//NC_FILE, &
                       '    forcingFileType     = netcdf', &
                       '    operand             = override'])

      saved_jasal = jasal
      saved_kmx = kmx
      call setup_minimal_grid_with_points(2)
      xz = [0.0_dp, 0.5_dp]
      yz = [0.0_dp, 0.5_dp]
      call realloc(sa1, ndx, fill=dmiss, keepExisting=.false.)
      kmx = 0
      jasal = 1
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 50.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, 'initial salinity NetCDF should initialize without nudging')
      if (success) then
         call f90_expect_near(sa1(1), 9.0_dp, 1.0e-6_dp, 'salinity should interpolate at simulation start')
         call f90_expect_near(sa1(2), 10.5_dp, 1.0e-6_dp, 'salinity should retain spatial variation')
      end if

      jasal = saved_jasal
      kmx = saved_kmx
      tstart_user = 0.0_dp
      if (allocated(sa1)) deallocate (sa1)
      call teardown_minimal_grid()
   end subroutine test_initial_salinity_netcdf_interpolates_at_start

   ! CDL lists dimensions in the reverse of the NetCDF Fortran API order.
   !$gtest
   subroutine test_initial_3d_salinity_two_timestamps() bind(C)
      call run_initial_3d_salinity_case('two_timestamps', 2, 'time, depth, y, x', &
                                       '21, 23, 25, 27, 1, 3, 5, 7, 31, 33, 35, 37, 11, 13, 15, 17', 9.0_dp)
   end subroutine test_initial_3d_salinity_two_timestamps

   !$gtest
   subroutine test_initial_3d_salinity_one_timestamp() bind(C)
      call run_initial_3d_salinity_case('one_timestamp', 1, 'time, depth, y, x', '21, 23, 25, 27, 1, 3, 5, 7', 4.0_dp)
   end subroutine test_initial_3d_salinity_one_timestamp

   !$gtest
   subroutine test_initial_3d_salinity_timeless() bind(C)
      call run_initial_3d_salinity_case('timeless', 0, 'depth, y, x', '21, 23, 25, 27, 1, 3, 5, 7', 4.0_dp)
   end subroutine test_initial_3d_salinity_timeless

   !$gtest
   subroutine test_initial_3d_salinity_permuted_axes() bind(C)
      call run_initial_3d_salinity_case('permuted_time', 2, 'x, depth, y, time', &
                                       '21, 31, 25, 35, 1, 11, 5, 15, 23, 33, 27, 37, 3, 13, 7, 17', &
                                       9.5_dp, sample_x=0.5_dp)
      call run_initial_3d_salinity_case('permuted_timeless', 0, 'x, y, depth', &
                                       '21, 1, 25, 5, 23, 3, 27, 7', 4.5_dp, sample_x=0.5_dp)
   end subroutine test_initial_3d_salinity_permuted_axes

   !$gtest
   subroutine test_initial_3d_salinity_uses_first_extra_slice() bind(C)
      call run_initial_3d_salinity_case('extra_axis', 2, 'x, depth, member, y, time', &
                                       '21, 31, 25, 35, 121, 131, 125, 135, 1, 11, 5, 15, 101, 111, 105, 115, '// &
                                       '23, 33, 27, 37, 123, 133, 127, 137, 3, 13, 7, 17, 103, 113, 107, 117', &
                                       9.5_dp, sample_x=0.5_dp)
   end subroutine test_initial_3d_salinity_uses_first_extra_slice

   subroutine run_initial_3d_salinity_case(case_name, snapshot_count, field_dimensions, field_values, expected_surface, sample_x)
      use m_flow, only: sa1, kmx, ndkx, kbot, ktop, zws, zcs, layertype, LAYTP_SIGMA
      use m_flowparameters, only: jasal
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_sferic, only: jsferic
      use m_ec_message, only: clear_ec_message, dump_ec_message_stack
      use messagehandling, only: mess, LEVEL_WARN

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), intent(in) :: case_name
      integer, intent(in) :: snapshot_count
      character(len=*), intent(in) :: field_dimensions
      character(len=*), intent(in) :: field_values
      real(dp), intent(in) :: expected_surface
      real(dp), intent(in), optional :: sample_x

      character(len=64) :: nc_file, ext_file
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: saved_kmx, saved_ndkx, saved_layertype
      integer :: saved_jasal
      character(len=1024) :: ec_message

      nc_file = 'test_initial_3d_salinity_'//case_name//'.nc'
      ext_file = 'test_initial_3d_salinity_'//case_name//'.ext'
      if (.not. create_layered_salinity_netcdf(trim(nc_file), snapshot_count, field_dimensions, field_values)) then
         return
      end if

      saved_kmx = kmx
      saved_ndkx = ndkx
      saved_layertype = layertype
      saved_jasal = jasal
      call setup_minimal_grid()
      if (present(sample_x)) then
         ! An off-centre point distinguishes X and Y in the interpolated result.
         xz(1) = sample_x
      end if
      kmx = 2
      ndkx = 3
      layertype = LAYTP_SIGMA
      jasal = 1
      call realloc(kbot, ndx, fill=2, keepExisting=.false.)
      call realloc(ktop, ndx, fill=3, keepExisting=.false.)
      if (allocated(zws)) deallocate (zws)
      allocate (zws(0:ndkx))
      zws = [-4.0_dp, -4.0_dp, -2.0_dp, 0.0_dp]
      call realloc(zcs, ndkx, keepExisting=.false.)
      call realloc(sa1, ndkx, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 50.0_dp
      jsferic = 0
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      call create_file(trim(ext_file), [ &
                       '[Spatial]', &
                       '    quantity            = initialSalinity', &
                       '    forcingFile         = '//trim(nc_file), &
                       '    forcingFileType     = netcdf', &
                       '    forcingVariableName = field', &
                       '    targetLayer         = 3D', &
                       '    operand             = override'])
      sa1 = 42.0_dp
      call clear_ec_message()
      call parse_spatial_block(trim(ext_file), bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, trim(ext_file), 'Spatial')
      call tree_destroy(bnd_ptr)
      call f90_expect_true(success, 'explicit 3D salinity initialization should succeed without nudging')
      if (success) then
         call f90_expect_near(sa1(2), expected_surface + 20.0_dp, 1.0e-6_dp, 'bottom layer must retain its depth-specific value')
         call f90_expect_near(sa1(3), expected_surface, 1.0e-6_dp, 'surface layer must retain its depth-specific value')
         call f90_expect_eq(sa1(1), 42.0_dp, '3D loading must not use the horizontal representative entry')
      end if

      call initialize_ec_module()
      call clear_ec_message()
      kmx = saved_kmx
      ndkx = saved_ndkx
      layertype = saved_layertype
      jasal = saved_jasal
      tstart_user = 0.0_dp
      deallocate (sa1, kbot, ktop, zws, zcs)
      call teardown_minimal_grid()

   end subroutine run_initial_3d_salinity_case

   !$gtest
   subroutine test_secchidepth_static_field_and_post_processing() bind(C)
      use m_heatfluxes, only: spatial_secchi_depth, secchi_depth_is_spatially_varying
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      character(len=*), parameter :: SAMPLE_FILE = "test_sd.xyz"
      character(len=*), parameter :: EXT_FILE = "test_sd.ext"

      call create_file(SAMPLE_FILE, ["-1.0 -1.0  3.5", &
                                     " 1.0 -1.0  3.5", &
                                     " 0.0  1.0  3.5"])
      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity            = secchidepth", &
                       "    forcingFile         = "//SAMPLE_FILE, &
                       "    forcingFileType     = sample", &
                       "    interpolationMethod = triangulation"])

      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      secchi_depth_is_spatially_varying = .false.
      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for secchidepth")
      call f90_expect_true(secchi_depth_is_spatially_varying, &
                           "secchi_depth_is_spatially_varying must be .true. after init")
      if (.not. f90_assert_true(allocated(spatial_secchi_depth), &
                                "spatial_secchi_depth must be allocated")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(spatial_secchi_depth) > 0, "spatial_secchi_depth must not be empty")) then
         call cleanup()
         return
      end if
      call f90_expect_near(spatial_secchi_depth(1), 3.5_dp, 1.0e-6_dp, &
                           "spatial_secchi_depth(1) should match the sample value")

      call cleanup()

   contains

      subroutine cleanup()
         secchi_depth_is_spatially_varying = .false.
         if (allocated(spatial_secchi_depth)) then
            deallocate (spatial_secchi_depth)
         end if
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_secchidepth_static_field_and_post_processing

   !$gtest
   !> Verifies that a frictioncoefficient [Spatial] block with an explicit frictionType=
   !! keyword causes set_friction_type_values_explicit to populate ifrcutp.
   !! This is the only quantity that triggers a third call after enable_quantity and
   !! is the regression test for set_friction_type_values_explicit being wired correctly.
   subroutine test_frictioncoefficient_with_explicit_frictiontype() bind(C)
      use m_flow, only: frcu, ifrcutp
      use m_flowgeom, only: lnx, xu, yu
      use m_physcoef, only: uniform_friction_type
      use m_Roughness, only: frictionTypeStringToInteger
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor
      use m_alloc, only: aerr

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr, expected_friction_type
      character(len=*), parameter :: SAMPLE_FILE = "test_frtype.xyz"
      character(len=*), parameter :: EXT_FILE = "test_frtype.ext"

      call create_file(SAMPLE_FILE, ["-1.0 -1.0  0.02", &
                                     " 1.0 -1.0  0.02", &
                                     " 0.0  1.0  0.02"])
      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity            = frictioncoefficient", &
                       "    forcingFile         = "//SAMPLE_FILE, &
                       "    forcingFileType     = sample", &
                       "    interpolationMethod = triangulation", &
                       "    frictionType        = Manning"])

      ! ARRANGE: get expected integer for Manning and force uniform_friction_type /= it
      call frictionTypeStringToInteger('Manning', expected_friction_type)
      uniform_friction_type = 0

      call setup_minimal_grid()
      lnx = 1
      call realloc(frcu, 1, fill=0.0_dp, keepExisting=.false.)
      if (allocated(xu)) deallocate (xu)
      if (allocated(yu)) deallocate (yu)
      allocate (xu(lnx), yu(lnx), stat=ierr)
      call aerr('xu/yu(lnx)', ierr, lnx)
      xu = [0.0_dp]
      yu = [0.0_dp]
      if (allocated(ifrcutp)) deallocate (ifrcutp)
      allocate (ifrcutp(lnx), stat=ierr)
      call aerr('ifrcutp(lnx)', ierr, lnx)
      ifrcutp = 0
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for frictioncoefficient with frictionType")
      if (.not. f90_assert_true(allocated(ifrcutp), "ifrcutp should be allocated")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(ifrcutp) > 0, "ifrcutp must not be empty")) then
         call cleanup()
         return
      end if
      call f90_expect_eq(ifrcutp(1), expected_friction_type, &
                         "ifrcutp(1) must equal the Manning integer from frictionTypeStringToInteger")

      call cleanup()

   contains

      subroutine cleanup()
         lnx = 0
         if (allocated(xu)) then
            deallocate (xu)
         end if
         if (allocated(yu)) then
            deallocate (yu)
         end if
         if (allocated(frcu)) then
            deallocate (frcu)
         end if
         if (allocated(ifrcutp)) then
            deallocate (ifrcutp)
         end if
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_frictioncoefficient_with_explicit_frictiontype

   !$gtest
   !> Verifies that an advectiontype [Spatial] block populates the iadv integer array
   !! via the resolve_integer_target + timespaceinitialfield_int path.
   !! Uses forcingFileType=insidePolygon since triangulation is not supported by
   !! timespaceinitialfield_int. The value comes from the value= keyword (transformcoef(1)),
   !! not from the polygon file itself.
   !! iadv is pointered to (not allocated) by resolve_integer_target and must therefore
   !! be pre-allocated here before init_spatial_fields is called.
   subroutine test_advectiontype_integer_field_populated() bind(C)
      use m_flowgeom, only: ndx2D, ndxi, lnx, xu, yu, iadv
      use m_alloc, only: realloc, aerr
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      character(len=*), parameter :: POL_FILE = "test_iadv.pol"
      character(len=*), parameter :: EXT_FILE = "test_iadv.ext"

      ! ARRANGE: a polygon that fully encloses the single cell at (0,0).
      call create_file(POL_FILE, [ &
                       "enclosing_polygon", &
                       "5  2", &
                       "-2.0  -2.0", &
                       " 2.0  -2.0", &
                       " 2.0   2.0", &
                       "-2.0   2.0", &
                       "-2.0  -2.0"])

      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity        = advectiontype", &
                       "    forcingFile     = "//POL_FILE, &
                       "    forcingFileType = Polygon", &
                       "    value           = 3"])

      call setup_minimal_grid()
      ndxi = ndx
      ndx2D = 0
      lnx = 1
      if (allocated(xu)) deallocate (xu)
      if (allocated(yu)) deallocate (yu)
      allocate (xu(lnx), yu(lnx), stat=ierr)
      call aerr('xu/yu(lnx)', ierr, lnx)
      xu = [0.0_dp]
      yu = [0.0_dp]
      ! iadv is only pointered to by resolve_integer_target, not allocated there.
      ! Pre-allocate here so the pointer assignment does not dereference garbage.
      call realloc(iadv, lnx, fill=0, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for advectiontype insidePolygon block")
      if (.not. f90_assert_true(allocated(iadv), "iadv should be allocated after init")) then
         call cleanup()
         return
      end if
      if (.not. f90_assert_true(size(iadv) > 0, "iadv must not be empty")) then
         call cleanup()
         return
      end if
      call f90_expect_eq(iadv(1), 3, "iadv(1) should be 3 (value= keyword via transformcoef(1))")

      call cleanup()

   contains

      subroutine cleanup()
         lnx = 0
         ndxi = 0
         ndx2D = 0
         if (allocated(xu)) then
            deallocate (xu)
         end if
         if (allocated(yu)) then
            deallocate (yu)
         end if
         if (allocated(iadv)) then
            deallocate (iadv)
         end if
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_advectiontype_integer_field_populated

   !$gtest
   subroutine test_waqbot_vertical_layer_selection() bind(C)
      use m_flow, only: kmx, kbot, ktop, kmxn
      use fm_location_types, only: TARGET_LAYER_BOTTOM, TARGET_LAYER_TOP, TARGET_LAYER_UNIFORM
      use timespace_parameters, only: OPERAND_OVERRIDE
      use unstruc_inifields, only: apply_waqbot_target_layer

      real(dp), dimension(1) :: input_2d
      real(dp), dimension(9) :: output_3d
      logical :: success

      kmx = 8
      call realloc(kbot, 1, fill=2, keepExisting=.false.)
      call realloc(ktop, 1, fill=7, keepExisting=.false.)
      call realloc(kmxn, 1, fill=8, keepExisting=.false.)
      input_2d = 1.0_dp

      output_3d = 0.0_dp
      success = apply_waqbot_target_layer(input_2d, output_3d, TARGET_LAYER_BOTTOM, 'initialwaqbottestbot', OPERAND_OVERRIDE)
      call f90_expect_true(success, "targetLayer should be accepted")
      call f90_expect_eq(output_3d(2), 1.0_dp, "targetLayer should select the active bottom layer")
      call f90_expect_eq(sum(output_3d), 1.0_dp, "targetLayer should update one layer")

      output_3d = 0.0_dp
      success = apply_waqbot_target_layer(input_2d, output_3d, TARGET_LAYER_TOP, 'initialwaqbottesttop', OPERAND_OVERRIDE)
      call f90_expect_true(success, "top targetLayer should be accepted")
      call f90_expect_eq(output_3d(7), 1.0_dp, "top targetLayer should select the active top layer")
      call f90_expect_eq(sum(output_3d), 1.0_dp, "top targetLayer should update one layer")

      output_3d = 0.0_dp
      success = apply_waqbot_target_layer(input_2d, output_3d, TARGET_LAYER_UNIFORM, 'initialwaqbottestall', OPERAND_OVERRIDE)
      call f90_expect_true(success, "all targetLayer should be accepted")
      call f90_expect_eq(sum(output_3d), 6.0_dp, "all targetLayer should update every active layer")

      output_3d = 0.0_dp
      success = apply_waqbot_target_layer(input_2d, output_3d, 4, 'initialwaqbottestl4', OPERAND_OVERRIDE)
      call f90_expect_true(success, "layer 4 should be accepted")
      call f90_expect_eq(output_3d(5), 1.0_dp, "layer 4 should be counted from the deepest model plane")
      call f90_expect_eq(sum(output_3d), 1.0_dp, "a fixed layer should update one layer")

      output_3d = 0.0_dp
      success = apply_waqbot_target_layer(input_2d, output_3d, 8, 'initialwaqbottestl8', OPERAND_OVERRIDE)
      call f90_expect_true(success, "layer 8 should be accepted")
      call f90_expect_eq(output_3d(9), 1.0_dp, "an inactive maximum layer should be initialized for restart")
      call f90_expect_eq(sum(output_3d), 1.0_dp, "a maximum fixed layer should update one layer")

      kmx = 0
      if (allocated(kbot)) deallocate (kbot)
      if (allocated(ktop)) deallocate (ktop)
      if (allocated(kmxn)) deallocate (kmxn)
   end subroutine test_waqbot_vertical_layer_selection

   !$gtest
   !> Verifies that the legacy-compatible waqmassbalancearea prefix registers a
   !! named mass-balance area and assigns its integer ID to enclosed cells.
   subroutine test_waqmassbalancearea_polygon_populated() bind(C)
      use m_flow, only: ndkx, kmx, kmxn
      use m_flowgeom, only: ndx2D, ndxi
      use m_flowtimes, only: irefdate, ti_mba, tzone, tstart_user
      use m_mass_balance_area, only: read_and_initialize_mass_balance_area
      use m_mass_balance_area_data, only: mbadef, mbaname, nomba
      use m_partitioninfo, only: jampi
      use m_polygon, only: m_polygon_destructor
      use m_unstruc_model_data, only: md_mbafile

      type(t_abort_threshold_guard) :: abort_threshold
      integer :: ierr
      character(len=*), parameter :: POL_FILE = "test_mba.pol"
      character(len=*), parameter :: MBA_FILE = "test_mba.ini"

      call create_file(POL_FILE, [ &
                       "enclosing_polygon", &
                       "5  2", &
                       "-2.0  -2.0", &
                       " 2.0  -2.0", &
                       " 2.0   2.0", &
                       "-2.0   2.0", &
                       "-2.0  -2.0"])
      call create_file(MBA_FILE, [ &
                       "[General]", &
                       "fileVersion = 1.00", &
                       "fileType    = massBalanceAreas", &
                       "", &
                       "[MassBalanceArea]", &
                       "name         = test_mba", &
                       "locationFile = "//POL_FILE])

      call setup_minimal_grid()
      jampi = 0
      md_mbafile = MBA_FILE
      ndxi = ndx
      ndkx = ndx
      ndx2D = 0
      kmx = 0
      call realloc(kmxn, ndx, fill=1, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      ti_mba = 60.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      nomba = 0
      if (allocated(mbaname)) deallocate (mbaname)
      if (allocated(mbadef)) deallocate (mbadef)
      allocate (mbaname(0))
      allocate (mbadef(ndkx), source=-999)
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      call read_and_initialize_mass_balance_area(MBA_FILE)

      if (.not. f90_assert_eq(nomba, 1, "one mass-balance area should be registered")) then
         call cleanup()
         return
      end if
      call f90_expect_streq(cstr(mbaname(1)), cstr("test_mba"), cstr("the mass-balance area suffix should be retained"))
      call f90_expect_eq(mbadef(1), 1, "the enclosed cell should belong to the registered area")

      call cleanup()

   contains

      subroutine cleanup()
         ti_mba = 0.0_dp
         nomba = 0
         ndxi = 0
         ndkx = 0
         ndx2D = 0
         deallocate (kmxn)
         if (allocated(mbaname)) then
            deallocate (mbaname)
         end if
         if (allocated(mbadef)) then
            deallocate (mbadef)
         end if
         ierr = m_polygon_destructor()
         call teardown_minimal_grid()
      end subroutine cleanup
   end subroutine test_waqmassbalancearea_polygon_populated

   !$gtest
   !> Verifies that an initialsalinity [Initial] block populates constituents(ISALT,:)
   !! via the static 3D path: timespaceinitialfield (2D interp) + initialfield2Dto3D_dbl_indx.
   !! constituents is pointered to by resolve_initial_3D_target and must be pre-allocated.
   !! kbot and ktop must also be pre-allocated for initialfield2Dto3D_dbl_indx to iterate layers.
   subroutine test_initialsalinity_3d_field_populated() bind(C)
      use m_transportdata, only: constituents, ISALT, NUMCONST
      use m_flow, only: ndkx, kmx, kbot, ktop, sa1
      use m_flowparameters, only: jasal
      use m_flowgeom, only: ndx2D, ndxi
      use m_alloc, only: realloc
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      character(len=*), parameter :: SAMPLE_FILE = "test_sal.xyz"
      character(len=*), parameter :: EXT_FILE = "test_sal.ext"

      call create_file(SAMPLE_FILE, ["-1.0 -1.0  1.5", &
                                     " 1.0 -1.0  1.5", &
                                     " 0.0  1.0  1.5"])
      call create_file(EXT_FILE, [ &
                       "[Initial]", &
                       "    quantity            = initialsalinity", &
                       "    forcingFile         = "//SAMPLE_FILE, &
                       "    forcingFileType     = sample", &
                       "    interpolationMethod = triangulation"])

      ! ARRANGE
      call setup_minimal_grid()
      ndxi = ndx
      ndx2D = 0
      kmx = 0
      ndkx = ndx ! for kmx=0: ndkx == ndx, one layer per cell
      NUMCONST = 1
      ISALT = 1
      jasal = 1

      call realloc(constituents, [NUMCONST, ndkx], fill=0.0_dp, keepExisting=.false.)
      call realloc(kbot, ndx, fill=1, keepExisting=.false.)
      call realloc(ktop, ndx, fill=1, keepExisting=.false.)
      call realloc(sa1, ndx, fill=0.0_dp, keepExisting=.false.)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Initial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for initialsalinity sample block")
      call f90_expect_near(sa1(1), 1.5_dp, 1.0e-6_dp, &
                           "sa1 should match the sample value after 2D interp + 3D expansion")

      ! CLEANUP
      jasal = 0
      NUMCONST = 0
      ISALT = 0
      ndkx = 0
      kmx = 0
      ndxi = 0
      ndx2D = 0
      if (allocated(constituents)) deallocate (constituents)
      if (allocated(kbot)) deallocate (kbot)
      if (allocated(ktop)) deallocate (ktop)
      call teardown_minimal_grid()
   end subroutine test_initialsalinity_3d_field_populated

   !$gtest
   !> Verifies that an initialverticalsalinityprofile [Spatial] block populates sa1
   !! via the UNC_LOC_3DV path in init_spatial_fields, which bypasses EC entirely and
   !! calls setinitialverticalprofilez directly with the polygon profile file..
   subroutine test_initialverticalsalinityprofile() bind(C)
      use m_flow, only: sa1, kmx, kmxx, kbot, ktop, zws, layertype, ndkx
      use m_flowgeom, only: ndx2D, ndxi
      use m_flowparameters, only: jasal
      use m_alloc, only: realloc
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      real(dp), parameter :: EXPECTED_SALINITY = 35.0_dp
      character(len=*), parameter :: PROFILE_FILE = "test_ivsp.pol"
      character(len=*), parameter :: EXT_FILE = "test_ivsp.ext"

      ! ARRANGE: polygon profile file with a constant 35 PSU from bed (-10 m) to surface (0 m).
      ! reapol reads this format: name / M N / depth1 value1 / depth2 value2 ...
      ! lineinterp uses xpl=depth and ypl=salinity value.
      call create_file(PROFILE_FILE, [ &
                       "salinityprofile", &
                       "2  2", &
                       "-10.0  35.0", &
                       "  0.0  35.0"])

      call create_file(EXT_FILE, [ &
                       "[Spatial]", &
                       "    quantity        = initialverticalsalinityprofile", &
                       "    forcingFile     = "//PROFILE_FILE, &
                       "    forcingFileType = Polygon", &
                       "    value           = 35.0"])

      ! Minimal flow geometry: 1 node, 1 sigma layer.
      call setup_minimal_grid()
      ndxi = ndx ! ndx == 1, set by setup_minimal_grid
      ndx2D = 0
      ndkx = ndx ! for kmx=1 and 1 node: ndkx = 1

      ! Resolver guard: jasal>0 and kmx>0 are required by resolve_initial_target.
      jasal = 1
      kmx = 1
      layertype = 0 ! sigma layers, avoids the LAYTP_Z branch

      call realloc(kbot, ndxi, fill=1, keepExisting=.false.)
      call realloc(ktop, ndxi, fill=1, keepExisting=.false.)
      call realloc(sa1, ndkx, fill=0.0_dp, keepExisting=.false.)

      ! zws(0:ndkx): zws(0)=bed interface, zws(1)=surface interface.
      ! setinitialverticalprofilez computes z_center(1) = 0.5*(zws(1)+zws(0)) = -5 m.
      if (allocated(zws)) deallocate (zws)
      allocate (zws(0:ndkx))
      zws(0) = -10.0_dp
      zws(1) = 0.0_dp

      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      ! ASSERT
      call f90_expect_true(success, &
                           "init_spatial_fields must succeed for initialverticalsalinityprofile")
      ! lineinterp: z_center=-5 lies in the profile range [-10,0], constant value 35 PSU.
      call f90_expect_near(sa1(1), EXPECTED_SALINITY, 1.0e-10_dp, &
                           "sa1(1) must equal the profile value interpolated at z_center=-5 m")

      ! CLEANUP
      jasal = 0
      kmx = 0
      ndkx = 0
      ndxi = 0
      ndx2D = 0
      if (allocated(sa1)) deallocate (sa1)
      if (allocated(kbot)) deallocate (kbot)
      if (allocated(ktop)) deallocate (ktop)
      if (allocated(zws)) deallocate (zws)
      call teardown_minimal_grid()
   end subroutine test_initialverticalsalinityprofile

   !$gtest
   !> Verifies that an initialverticalsedfracprofile [Spatial] block populates
   !! the selected sediment constituent using absolute z coordinates.
   subroutine test_initialverticalsedfracprofile() bind(C)
      use m_flow, only: kmx, kbot, ktop, zws, ndkx
      use m_flowgeom, only: ndx2D, ndxi
      use m_sediment, only: stm_included
      use m_transportdata, only: constituents, const_names, NUMCONST
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      character(len=*), parameter :: PROFILE_FILE = "test_sedfrac_z_profile.pol"
      character(len=*), parameter :: EXT_FILE = "test_sedfrac_z_profile.ext"

      call create_file(PROFILE_FILE, [ &
                       "sedfracprofile", &
                       "2  2", &
                       "-10.0  2.0", &
                       "  0.0  4.0"])
      call create_file(EXT_FILE, [character(len=128) :: &
                                  "[Spatial]", &
                                  "    quantity        = initialverticalsedfracprofileSediment_sand", &
                                  "    forcingFile     = "//PROFILE_FILE, &
                                  "    forcingFileType = Polygon"])

      call setup_minimal_grid()
      ndxi = ndx
      ndx2D = 0
      ndkx = ndx
      kmx = 1
      stm_included = .true.
      NUMCONST = 1

      call realloc(kbot, ndxi, fill=1, keepExisting=.false.)
      call realloc(ktop, ndxi, fill=1, keepExisting=.false.)
      if (allocated(zws)) deallocate (zws)
      allocate (zws(0:ndkx))
      zws = [-10.0_dp, 0.0_dp]
      if (allocated(constituents)) deallocate (constituents)
      allocate (constituents(NUMCONST, ndkx), source=0.0_dp)
      if (allocated(const_names)) deallocate (const_names)
      allocate (const_names(NUMCONST))
      const_names(1) = "Sediment_sand"

      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, "z sediment profile initialization should succeed")
      call f90_expect_near(constituents(1, 1), 3.0_dp, 1.0e-10_dp, &
                           "z profile should be evaluated at the absolute layer-center elevation")

      stm_included = .false.
      NUMCONST = 0
      kmx = 0
      ndkx = 0
      ndxi = 0
      ndx2D = 0
      if (allocated(kbot)) deallocate (kbot)
      if (allocated(ktop)) deallocate (ktop)
      if (allocated(zws)) deallocate (zws)
      if (allocated(constituents)) deallocate (constituents)
      if (allocated(const_names)) deallocate (const_names)
      call teardown_minimal_grid()
   end subroutine test_initialverticalsedfracprofile

   !$gtest
   !> Verifies that an initialverticalsigmasedfracprofile [Spatial] block populates
   !! the selected sediment constituent using sigma coordinates.
   subroutine test_initialverticalsigmasedfracprofile() bind(C)
      use m_flow, only: kmx, kbot, ktop, zws, ndkx, s1
      use m_flowgeom, only: ndx2D, ndxi, bl
      use m_sediment, only: stm_included
      use m_transportdata, only: constituents, const_names, NUMCONST
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_polygon, only: m_polygon_destructor

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: ierr
      character(len=*), parameter :: PROFILE_FILE = "test_sedfrac_sigma_profile.pol"
      character(len=*), parameter :: EXT_FILE = "test_sedfrac_sigma_profile.ext"

      call create_file(PROFILE_FILE, [ &
                       "sedfracprofile", &
                       "2  2", &
                       "0.0  10.0", &
                       "1.0  20.0"])
      call create_file(EXT_FILE, [character(len=128) :: &
                                  "[Spatial]", &
                                  "    quantity        = initialverticalsigmasedfracprofileSediment_sand", &
                                  "    forcingFile     = "//PROFILE_FILE, &
                                  "    forcingFileType = Polygon"])

      call setup_minimal_grid()
      ndxi = ndx
      ndx2D = 0
      ndkx = ndx
      kmx = 1
      stm_included = .true.
      NUMCONST = 1

      call realloc(kbot, ndxi, fill=1, keepExisting=.false.)
      call realloc(ktop, ndxi, fill=1, keepExisting=.false.)
      call realloc(bl, ndxi, fill=-10.0_dp, keepExisting=.false.)
      call realloc(s1, ndxi, fill=0.0_dp, keepExisting=.false.)
      if (allocated(zws)) deallocate (zws)
      allocate (zws(0:ndkx))
      zws = [-10.0_dp, 0.0_dp]
      if (allocated(constituents)) deallocate (constituents)
      allocate (constituents(NUMCONST, ndkx), source=0.0_dp)
      if (allocated(const_names)) deallocate (const_names)
      allocate (const_names(NUMCONST))
      const_names(1) = "Sediment_sand"

      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      ierr = m_polygon_destructor()

      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, "sigma sediment profile initialization should succeed")
      call f90_expect_near(constituents(1, 1), 15.0_dp, 1.0e-10_dp, &
                           "sigma profile should be evaluated at the layer-center sigma coordinate")

      stm_included = .false.
      NUMCONST = 0
      kmx = 0
      ndkx = 0
      ndxi = 0
      ndx2D = 0
      if (allocated(kbot)) deallocate (kbot)
      if (allocated(ktop)) deallocate (ktop)
      if (allocated(bl)) deallocate (bl)
      if (allocated(s1)) deallocate (s1)
      if (allocated(zws)) deallocate (zws)
      if (allocated(constituents)) deallocate (constituents)
      if (allocated(const_names)) deallocate (const_names)
      call teardown_minimal_grid()
   end subroutine test_initialverticalsigmasedfracprofile

   !$gtest
   !> Verifies that a frictioncoefficient block with forcingFileType=1dField applies
   !! the [Global] value to all 1D links when no [Branch] blocks are present.
   !! Does not require a real 1D network: with no [Branch] blocks, spaceInit1dField
   !! is never called and the global fallback in init_field1d_block is the only code path.
   subroutine test_field1d_global_value_applied_to_frictioncoefficient() bind(C)
      use m_flow, only: frcu
      use m_flowgeom, only: lnx, lnx1d
      use unstruc_inifields, only: finalize_1dfield_global_values

      type(t_abort_threshold_guard) :: abort_threshold
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      character(len=*), parameter :: FIELD1D_FILE = "test_fr1d.ini"
      character(len=*), parameter :: EXT_FILE = "test_fr1d.ext"

      call create_file(FIELD1D_FILE, [ &
                       "[General]", &
                       "    fileVersion = 1.00", &
                       "    fileType    = 1dField", &
                       "", &
                       "[Global]", &
                       "    quantity = frictioncoefficient", &
                       "    unit     = -", &
                       "    value    = 0.025"])

      call create_file(EXT_FILE, [ &
                       "[Parameter]", &
                       "    quantity        = frictioncoefficient", &
                       "    forcingFile     = "//FIELD1D_FILE, &
                       "    forcingFileType = 1dField"])

      ! ARRANGE: one 1D flow link; no 1D network needed because there are no [Branch] blocks.
      lnx = 1
      lnx1d = 1
      call realloc(frcu, lnx, fill=0.0_dp, keepExisting=.false.)
      call abort_threshold%set(LEVEL_FATAL)
      call setup_minimal_grid()
      call initialize_ec_module()

      ! ACT
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Parameter')
      call tree_destroy(bnd_ptr)
      call finalize_1dfield_global_values()

      ! ASSERT
      call f90_expect_true(success, "init_spatial_fields should succeed for a 1dField frictioncoefficient block")
      call f90_expect_near(frcu(1), 0.025_dp, 1.0e-6_dp, &
                           "frcu(1) should equal the global value from the [Global] block")

      ! CLEANUP
      lnx = 0
      lnx1d = 0
      if (allocated(frcu)) deallocate (frcu)
      call teardown_minimal_grid()
   end subroutine test_field1d_global_value_applied_to_frictioncoefficient

   !$gtest
   subroutine test_scalar_meteo_bcascii_matrix() bind(C)
      character(len=*), parameter :: BC_FILE = 'test_scalar_meteo.bc'
      character(len=*), parameter :: EXT_FILE = 'test_scalar_meteo.ext'
      integer :: i

      do i = 1, NUM_SCALAR_METEO_CASES
         call reset_scalar_meteo_state()
         call create_scalar_meteo_bc(BC_FILE, SCALAR_METEO_QUANTITIES(i), SCALAR_METEO_VALUES(i))
         call run_scalar_meteo_case(SCALAR_METEO_QUANTITIES(i), BC_FILE, 'bcascii', EXT_FILE, SCALAR_METEO_VALUES(i))
      end do

      call cleanup_scalar_meteo_state()
   end subroutine test_scalar_meteo_bcascii_matrix

   !$gtest
   subroutine test_scalar_meteo_netcdf_matrix() bind(C)
      character(len=*), parameter :: NC_FILE = 'test_scalar_meteo.nc'
      character(len=*), parameter :: EXT_FILE = 'test_scalar_meteo_netcdf.ext'
      integer :: i

      call create_meteo_netcdf(NC_FILE, scalar_source=.true.)
      do i = 1, NUM_SCALAR_METEO_CASES
         call reset_scalar_meteo_state()
         call run_scalar_meteo_case(SCALAR_METEO_QUANTITIES(i), NC_FILE, 'netcdf', EXT_FILE, SCALAR_METEO_VALUES(i))
      end do

      call cleanup_scalar_meteo_state()
   end subroutine test_scalar_meteo_netcdf_matrix

   !$gtest
   subroutine test_gridded_meteo_netcdf_matrix() bind(C)
      character(len=*), parameter :: NC_FILE = 'test_gridded_meteo.nc'
      character(len=*), parameter :: EXT_FILE = 'test_gridded_meteo.ext'
      integer :: i

      call create_meteo_netcdf(NC_FILE, scalar_source=.false.)
      do i = 1, NUM_SCALAR_METEO_CASES
         call reset_scalar_meteo_state()
         call run_scalar_meteo_case(SCALAR_METEO_QUANTITIES(i), NC_FILE, 'netcdf', EXT_FILE, SCALAR_METEO_VALUES(i))
      end do
      call cleanup_scalar_meteo_state()
   end subroutine test_gridded_meteo_netcdf_matrix

   !$gtest
   subroutine test_construct_mask_boundary_domain() bind(C)
      use m_flowgeom_mask, only: construct_mask
      use m_flowgeom, only: ln, lnx, lnx1d, ndx2d, prof1d
      use fm_location_types, only: UNC_LOC_S, UNC_LOC_S3D, UNC_LOC_U, SPATIAL_LOCATION_1D, SPATIAL_LOCATION_2D, SPATIAL_LOCATION_ALL

      integer, dimension(3), parameter :: SPATIAL_TYPES = [SPATIAL_LOCATION_1D, SPATIAL_LOCATION_2D, SPATIAL_LOCATION_ALL]
      integer, dimension(2), parameter :: LOCATION_TYPES = [UNC_LOC_S, UNC_LOC_S3D]
      integer, dimension(4, 3), parameter :: EXPECTED = reshape([0, 1, 1, 0, 1, 0, 0, 1, 1, 1, 1, 1], [4, 3])
      integer, dimension(:), allocatable :: mask
      integer :: i, j, ierr

      call setup_minimal_grid_with_points(4)
      ndxi = 3
      ndx2d = 1
      lnx1d = 1
      lnx = 2
      call realloc(ln, [2, lnx], keepExisting=.false., fill=0)
      ln(:, 1) = [2, 3] ! Internal 1D link between 1D internal nodes 2 and 3
      ln(:, 2) = [4, 1] ! 2D boundary link from 2D boundary node 4 to 2D internal node 1
      call realloc(prof1d, [3, lnx1d], keepExisting=.false., fill=0.0_dp)
      prof1d(1, 1) = -1.0_dp

      do i = 1, size(LOCATION_TYPES)
         do j = 1, size(SPATIAL_TYPES)
            call construct_mask(mask, LOCATION_TYPES(i), SPATIAL_TYPES(j))
            if (.not. f90_assert_eq(size(mask), ndx, 'the default mask must include boundary cells')) then
               return
            end if
            call f90_expect_true(all(mask == EXPECTED(:, j)), 'full-domain spatial selection must be preserved')
            call construct_mask(mask, LOCATION_TYPES(i), SPATIAL_TYPES(j), exclude_boundary_nodes=.true.)
            if (.not. f90_assert_eq(size(mask), ndxi, 'an internal mask must exclude boundary cells')) then
               return
            end if
            call f90_expect_true(all(mask == EXPECTED(1:ndxi, j)), 'link connectivity must not select excluded boundary cells')
         end do
      end do

      call construct_mask(mask, UNC_LOC_S, SPATIAL_LOCATION_1D, exclude_boundary_nodes=.false.)
      call f90_expect_eq(size(mask), ndx, 'explicit false must retain the full cell domain')
      call construct_mask(mask, UNC_LOC_U, SPATIAL_LOCATION_ALL, exclude_boundary_nodes=.true.)
      call f90_expect_eq(size(mask), lnx, 'boundary-cell exclusion must not change link masks')
      call f90_expect_true(all(mask == 1), 'link selection must be unchanged')

      kcs = [0, 1, 1, 1]
      lnx = 0
      lnx1d = 0
      call construct_mask(mask, UNC_LOC_S, SPATIAL_LOCATION_ALL, target_mask_file='', ierr=ierr, exclude_boundary_nodes=.true.)
      call f90_expect_eq(ierr, 0, 'empty polygon selection should succeed')
      call f90_expect_true(all(mask == [0, 1, 1]), 'default cell activation must respect the internal domain')
      call teardown_minimal_grid()
   end subroutine test_construct_mask_boundary_domain

   !$gtest
   subroutine test_static_vegetation_masks_exclude_boundary_cells() bind(C)
      use m_flowtimes, only: irefdate, tzone, tstart_user
      use m_vegetation, only: stemdiam, stemdens, stemheight
      use m_polygon, only: m_polygon_destructor
      type(t_abort_threshold_guard) :: abort_threshold

      character(len=*), parameter :: EXT_FILE = 'test_static_vegetation_masks.ext'
      character(len=*), parameter :: POL_FILE = 'test_static_vegetation_masks.pol'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: i, ierr
      integer :: threshold_abort

      call setup_minimal_grid_with_points(4)
      ndxi = 2
      xz = [0.0_dp, 2.0_dp, 0.0_dp, 2.0_dp]
      call realloc(stemdiam, ndx, keepExisting=.false., fill=7.0_dp)
      call realloc(stemdens, ndx, keepExisting=.false., fill=7.0_dp)
      call realloc(stemheight, ndx, keepExisting=.false., fill=7.0_dp)
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      ierr = m_polygon_destructor()
      call create_file(POL_FILE, ['vegetation', '5 2', '-1.0 -1.0', '1.0 -1.0', '1.0 1.0', '-1.0 1.0', '-1.0 -1.0'])
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       'quantity = stemdiameter', &
                       'targetMaskFile = '//POL_FILE, &
                       'interpolationMethod = constant', &
                       'operand = override', &
                       'dataValue = 0.0035', &
                       '[Spatial]', &
                       'quantity = stemdensity', &
                       'targetMaskFile = '//POL_FILE, &
                       'interpolationMethod = constant', &
                       'operand = override', &
                       'dataValue = 11.11', &
                       '[Spatial]', &
                       'quantity = stemheight', &
                       'targetMaskFile = '//POL_FILE, &
                       'interpolationMethod = constant', &
                       'operand = override', &
                       'dataValue = 0.36'])
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      do i = 1, 3
         block_ptr => bnd_ptr%child_nodes(i)%node_ptr
         success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
         call f90_expect_true(success, 'static vegetation masks must match the internal target coordinates')
      end do
      call tree_destroy(bnd_ptr)

      call f90_expect_near(stemdiam(1), 0.0035_dp, 1.0e-12_dp, 'selected internal cell should receive its stem diameter')
      call f90_expect_near(stemdens(1), 11.11_dp, 1.0e-12_dp, 'selected internal cell should receive its stem density')
      call f90_expect_near(stemheight(1), 0.36_dp, 1.0e-12_dp, 'selected internal cell should receive its stem height')
      call f90_expect_true(all(stemdiam(2:ndx) == 7.0_dp), 'unselected and boundary stem diameters must remain untouched')
      call f90_expect_true(all(stemdens(2:ndx) == 7.0_dp), 'unselected and boundary stem densities must remain untouched')
      call f90_expect_true(all(stemheight(2:ndx) == 7.0_dp), 'unselected and boundary stem heights must remain untouched')
      ierr = m_polygon_destructor()
      call teardown_minimal_grid()
   end subroutine test_static_vegetation_masks_exclude_boundary_cells

   !$gtest
   subroutine test_single_quantity_multiple_target_masks() bind(C)
      use m_flowtimes, only: irefdate, tzone, tunit, tstart_user
      use m_meteo, only: ec_gettimespacevalue_by_itemID, ecInstancePtr, item_airpressure

      character(len=*), parameter :: EXT_FILE = 'test_connection_masks.ext'
      character(len=*), parameter :: BC_A = 'test_connection_mask_a.bc', BC_B = 'test_connection_mask_b.bc'
      character(len=*), parameter :: POL_A = 'test_connection_mask_a.pol', POL_B = 'test_connection_mask_b.pol'
      type(tree_data), pointer :: bnd_ptr, block_ptr
      logical :: success
      integer :: i
      integer :: threshold_abort
      real(dp), dimension(4) :: expected
      type(t_abort_threshold_guard) :: abort_threshold

      call setup_minimal_grid_with_points(4)
      ndxi = 2
      xz = [0.0_dp, 1.0_dp, 2.0_dp, 3.0_dp]
      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call initialize_ec_module()
      call create_scalar_meteo_bc(BC_A, 'airpressure', 10.0_dp)
      call create_scalar_meteo_bc(BC_B, 'airpressure', 20.0_dp)
      call create_file(POL_A, ['mask_a', '5 2', '-0.5 -1.0', '1.5 -1.0', '1.5 1.0', '-0.5 1.0', '-0.5 -1.0'])
      call create_file(POL_B, ['mask_b', '5 2', '0.5 -1.0', '2.5 -1.0', '2.5 1.0', '0.5 1.0', '0.5 -1.0'])
      call create_file(EXT_FILE, [ &
                       '[Spatial]', &
                       'quantity = airpressure', &
                       'forcingFile = '//BC_A, &
                       'forcingFileType = bcascii', &
                       'targetMaskFile = '//POL_A, &
                       'operand = override', &
                       '[Spatial]', &
                       'quantity = airpressure', &
                       'forcingFile = '//BC_B, &
                       'forcingFileType = bcascii', &
                       'targetMaskFile = '//POL_B, &
                       'operand = override'])
      call parse_spatial_block(EXT_FILE, bnd_ptr, block_ptr)
      do i = 1, 2
         block_ptr => bnd_ptr%child_nodes(i)%node_ptr
         success = init_spatial_fields(block_ptr, BASE_DIR, EXT_FILE, 'Spatial')
         call f90_expect_true(success, 'masked spatial block should initialize')
      end do
      call tree_destroy(bnd_ptr)

      air_pressure = 0.0_dp
      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_airpressure, irefdate, tzone, tunit, 0.0_dp)
      call f90_expect_true(success, 'masked contributions should update at t=0')
      expected = [10.0_dp, 20.0_dp, 20.0_dp, 0.0_dp]
      do i = 1, 4
         call f90_expect_near(air_pressure(i), expected(i), 1.0e-6_dp, 'each block must retain its own target mask')
      end do
      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_airpressure, irefdate, tzone, tunit, 50.0_dp)
      call f90_expect_true(success, 'masked contributions should update at t=50')
      expected = [11.0_dp, 21.0_dp, 21.0_dp, 0.0_dp]
      do i = 1, 4
         call f90_expect_near(air_pressure(i), expected(i), 1.0e-6_dp, 'connection masks must survive subsequent updates')
      end do

      call teardown_minimal_grid()
   end subroutine test_single_quantity_multiple_target_masks

   subroutine run_scalar_meteo_case(quantity, forcing_file, forcing_file_type, ext_file, expected_value)
      use m_flowtimes, only: irefdate, tzone, tunit, tstart_user
      use m_meteo, only: ec_gettimespacevalue_by_itemID, ecInstancePtr, initialize_ec_module
      use m_ec_parameters, only: ec_undef_int

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=*), intent(in) :: quantity
      character(len=*), intent(in) :: forcing_file
      character(len=*), intent(in) :: forcing_file_type
      character(len=*), intent(in) :: ext_file
      real(dp), intent(in) :: expected_value

      type(tree_data), pointer :: bnd_ptr, block_ptr
      real(dp), dimension(:), pointer :: target_data
      integer :: item_id
      logical :: success

      call create_file(ext_file, [ &
                       '[Spatial]', &
                       '    quantity        = '//trim(quantity), &
                       '    forcingFile     = '//trim(forcing_file), &
                       '    forcingFileType = '//trim(forcing_file_type)])

      irefdate = 20000101
      tzone = 0.0_dp
      tstart_user = 0.0_dp
      call abort_threshold%set(LEVEL_FATAL)
      call parse_spatial_block(ext_file, bnd_ptr, block_ptr)
      success = init_spatial_fields(block_ptr, BASE_DIR, ext_file, 'Spatial')
      call tree_destroy(bnd_ptr)

      call f90_expect_true(success, trim(quantity)//' should initialize from '//trim(forcing_file_type))
      if (.not. success) return

      call scalar_meteo_target(quantity, item_id, target_data)
      call f90_expect_true(item_id /= ec_undef_int, trim(quantity)//' should have a target item')
      call f90_expect_true(associated(target_data), trim(quantity)//' should have target storage')
      if (item_id == ec_undef_int .or. .not. associated(target_data)) return

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_id, irefdate, tzone, tunit, 0.0_dp, target_array=target_data)
      call f90_expect_true(success, trim(quantity)//' should update at t=0')
      if (trim(forcing_file_type) == 'netcdf') then
         call f90_expect_near(ecInstancePtr%ecFileReadersPtr(1)%ptr%items(1)%ptr%sourceT0FieldPtr%arr1dPtr(1), expected_value, &
                              1.0e-6_dp, trim(quantity)//' source value at t=0')
      end if
      call f90_expect_near(target_data(1), expected_value, 1.0e-6_dp, trim(quantity)//' value at t=0')

      success = ec_gettimespacevalue_by_itemID(ecInstancePtr, item_id, irefdate, tzone, tunit, 50.0_dp, target_array=target_data)
      call f90_expect_true(success, trim(quantity)//' should update at t=50')
      call f90_expect_near(target_data(1), expected_value + 1.0_dp, 1.0e-6_dp, trim(quantity)//' interpolated value at t=50')
   end subroutine run_scalar_meteo_case

   subroutine scalar_meteo_target(quantity, item_id, target_data)
      use m_meteo, only: item_air_density, item_airpressure, item_air_temperature, item_cloudiness, &
                         item_dew_point_temperature, item_relative_humidity, item_latent_heat_flux, item_long_wave_radiation, &
                         item_solar_radiation, item_sensible_heat_flux, item_stressx, item_stressy, item_windx, item_windy, item_sea_surface_temperature
      use m_wind, only: air_density, air_pressure, air_temperature, cloudiness, dew_point_temperature, relative_humidity, &
                        latent_heat_flux, long_wave_radiation, solar_radiation, sensible_heat_flux, wx, wy, sea_surface_temperature
      use m_flow, only: wdsu_x, wdsu_y
      use string_module, only: str_tolower

      character(len=*), intent(in) :: quantity
      integer, intent(out) :: item_id
      real(dp), dimension(:), pointer, intent(out) :: target_data

      item_id = -999
      target_data => null()
      select case (str_tolower(quantity))
      case ('airdensity')
         item_id = item_air_density
         target_data => air_density
      case ('airpressure')
         item_id = item_airpressure
         target_data => air_pressure
      case ('airtemperature')
         item_id = item_air_temperature
         target_data => air_temperature
      case ('cloudiness')
         item_id = item_cloudiness
         target_data => cloudiness
      case ('dewpoint')
         item_id = item_dew_point_temperature
         target_data => dew_point_temperature
      case ('humidity')
         item_id = item_relative_humidity
         target_data => relative_humidity
      case ('latentheatflux')
         item_id = item_latent_heat_flux
         target_data => latent_heat_flux
      case ('longwaveradiation')
         item_id = item_long_wave_radiation
         target_data => long_wave_radiation
      case ('netsolarradiation', 'solarradiation')
         item_id = item_solar_radiation
         target_data => solar_radiation
      case ('sensibleheatflux')
         item_id = item_sensible_heat_flux
         target_data => sensible_heat_flux
      case ('stressx')
         item_id = item_stressx
         target_data => wdsu_x
      case ('stressy')
         item_id = item_stressy
         target_data => wdsu_y
      case ('windx')
         item_id = item_windx
         target_data => wx
      case ('windy')
         item_id = item_windy
         target_data => wy
      case ('seasurfacetemperature')
         item_id = item_sea_surface_temperature
         target_data => sea_surface_temperature
      end select
   end subroutine scalar_meteo_target

   subroutine create_scalar_meteo_bc(filename, quantity, initial_value)
      character(len=*), intent(in) :: filename
      character(len=*), intent(in) :: quantity
      real(dp), intent(in) :: initial_value
      character(len=64) :: value0, value1

      write (value0, '(es24.16)') initial_value
      write (value1, '(es24.16)') initial_value + 2.0_dp
      call create_file(filename, [ &
                       '[General]', &
                       '    fileVersion           = 1.01', &
                       '    fileType              = boundConds', &
                       '', &
                       '[forcing]', &
                       '    name                  = global', &
                       '    function              = timeseries', &
                       '    timeInterpolation     = linear', &
                       '    quantity              = time', &
                       '    unit                  = seconds since 2000-01-01 00:00:00', &
                       '    quantity              = '//trim(quantity), &
                       '    unit                  = 1', &
                       '    0    '//trim(value0), &
                       '    100  '//trim(value1)])
   end subroutine create_scalar_meteo_bc

   subroutine create_meteo_netcdf(filename, scalar_source)
      use netcdf

      character(len=*), intent(in) :: filename
      logical, intent(in) :: scalar_source
      integer :: ncid, time_dimid, x_dimid, y_dimid, time_varid, x_varid, y_varid
      integer, dimension(NUM_SCALAR_METEO_CASES) :: variable_ids
      integer :: i, ierr
      real(dp), dimension(2) :: times, x_coord, y_coord
      real(dp), dimension(2, 2, 2) :: values

      x_dimid = -1
      y_dimid = -1
      x_varid = -1
      y_varid = -1

      call check_meteo_netcdf(nf90_create(filename, NF90_CLOBBER, ncid), 'create NetCDF file')
      call check_meteo_netcdf(nf90_def_dim(ncid, 'time', 2, time_dimid), 'define time dimension')
      call check_meteo_netcdf(nf90_def_dim(ncid, 'x', 2, x_dimid), 'define x dimension')
      call check_meteo_netcdf(nf90_def_dim(ncid, 'y', 2, y_dimid), 'define y dimension')

      call check_meteo_netcdf(nf90_def_var(ncid, 'time', NF90_DOUBLE, [time_dimid], time_varid), 'define time')
      call check_meteo_netcdf(nf90_put_att(ncid, time_varid, 'standard_name', 'time'), 'set time standard name')
      call check_meteo_netcdf(nf90_put_att(ncid, time_varid, 'units', 'seconds since 2000-01-01 00:00:00'), 'set time units')
      call check_meteo_netcdf(nf90_def_var(ncid, 'x', NF90_DOUBLE, [x_dimid], x_varid), 'define x')
      call check_meteo_netcdf(nf90_put_att(ncid, x_varid, 'standard_name', 'projection_x_coordinate'), 'set x standard name')
      call check_meteo_netcdf(nf90_def_var(ncid, 'y', NF90_DOUBLE, [y_dimid], y_varid), 'define y')
      call check_meteo_netcdf(nf90_put_att(ncid, y_varid, 'standard_name', 'projection_y_coordinate'), 'set y standard name')

      do i = 1, NUM_SCALAR_METEO_CASES
         if (scalar_source) then
            call check_meteo_netcdf(nf90_def_var(ncid, trim(SCALAR_METEO_VARIABLES(i)), NF90_DOUBLE, &
                                                 [time_dimid], variable_ids(i)), &
                                    'define '//trim(SCALAR_METEO_VARIABLES(i)))
         else
            call check_meteo_netcdf(nf90_def_var(ncid, trim(SCALAR_METEO_VARIABLES(i)), NF90_DOUBLE, &
                                                 [x_dimid, y_dimid, time_dimid], variable_ids(i)), &
                                    'define '//trim(SCALAR_METEO_VARIABLES(i)))
         end if
         call check_meteo_netcdf(nf90_put_att(ncid, variable_ids(i), 'standard_name', trim(SCALAR_METEO_STANDARD_NAMES(i))), &
                                 'set '//trim(SCALAR_METEO_VARIABLES(i))//' standard name')
         if (.not. scalar_source) then
            call check_meteo_netcdf(nf90_put_att(ncid, variable_ids(i), 'coordinates', 'x y'), &
                                    'set '//trim(SCALAR_METEO_VARIABLES(i))//' coordinates')
         end if
      end do

      call check_meteo_netcdf(nf90_enddef(ncid), 'finish NetCDF definition')
      times = [0.0_dp, 100.0_dp]
      x_coord = [-1.0_dp, 1.0_dp]
      y_coord = [-1.0_dp, 1.0_dp]
      call check_meteo_netcdf(nf90_put_var(ncid, time_varid, times), 'write time')
      call check_meteo_netcdf(nf90_put_var(ncid, x_varid, x_coord), 'write x')
      call check_meteo_netcdf(nf90_put_var(ncid, y_varid, y_coord), 'write y')
      do i = 1, NUM_SCALAR_METEO_CASES
         if (scalar_source) then
            ierr = nf90_put_var(ncid, variable_ids(i), [SCALAR_METEO_VALUES(i), SCALAR_METEO_VALUES(i) + 2.0_dp])
         else
            values(:, :, 1) = SCALAR_METEO_VALUES(i)
            values(:, :, 2) = SCALAR_METEO_VALUES(i) + 2.0_dp
            ierr = nf90_put_var(ncid, variable_ids(i), values)
         end if
         call check_meteo_netcdf(ierr, 'write '//trim(SCALAR_METEO_VARIABLES(i)))
      end do
      call check_meteo_netcdf(nf90_close(ncid), 'close NetCDF file')
   end subroutine create_meteo_netcdf

   subroutine check_meteo_netcdf(ierr, operation)
      use netcdf, only: nf90_noerr

      integer, intent(in) :: ierr
      character(len=*), intent(in) :: operation

      call f90_expect_eq(ierr, nf90_noerr, operation)
   end subroutine check_meteo_netcdf

   subroutine reset_scalar_meteo_state()
      use m_flow, only: wdsu, wdsu_x, wdsu_y
      use m_flowgeom, only: lnx, xu, yu
      use m_flowparameters, only: itempforcingtyp
      use m_meteo, only: initialize_ec_module
      use m_wind, only: wx, wy, ec_pwxwy_x, ec_pwxwy_y, ec_pwxwy_c, ec_charnock, wcharnock, &
                        air_pressure, pseudo_air_pressure, water_level_correction, rain, qext, air_temperature, &
                        dew_point_temperature, relative_humidity, cloudiness, air_density, solar_radiation, &
                        net_solar_radiation, long_wave_radiation, sensible_heat_flux, latent_heat_flux, &
                        jawind, jaspacevarcharn, jawindstressgiven, jastresstowind, ja_airdensity, jarain, jaevap, jaqin, jaQext, &
                        solar_radiation_available, net_solar_radiation_available, long_wave_radiation_available, &
                        sensible_heat_flux_available, latent_heat_flux_available, air_pressure_available, &
                        pseudo_air_pressure_available, water_level_correction_available

      call initialize_ec_module()
      call release_scalar_meteo_arrays()
      jawind = 0
      jaspacevarcharn = 0
      jawindstressgiven = 0
      jastresstowind = 0
      ja_airdensity = 0
      jarain = 0
      jaevap = 0
      jaqin = 0
      jaQext = 0
      solar_radiation_available = .false.
      net_solar_radiation_available = .false.
      long_wave_radiation_available = .false.
      sensible_heat_flux_available = .false.
      latent_heat_flux_available = .false.
      air_pressure_available = .false.
      pseudo_air_pressure_available = .false.
      water_level_correction_available = .false.
      itempforcingtyp = 0

      call setup_minimal_grid()
      lnx = 1
      allocate (xu(lnx), yu(lnx))
      xu = 0.0_dp
      yu = 0.0_dp
   end subroutine reset_scalar_meteo_state

   subroutine cleanup_scalar_meteo_state()
      use m_flowgeom, only: lnx
      use m_meteo, only: initialize_ec_module

      call initialize_ec_module()
      call release_scalar_meteo_arrays()
      lnx = 0
   end subroutine cleanup_scalar_meteo_state

   subroutine release_scalar_meteo_arrays()
      use m_flow, only: wdsu, wdsu_x, wdsu_y
      use m_flowgeom, only: lnx, xu, yu
      use m_wind, only: wx, wy, ec_pwxwy_x, ec_pwxwy_y, ec_pwxwy_c, ec_charnock, wcharnock, &
                        air_pressure, pseudo_air_pressure, water_level_correction, rain, qext, air_temperature, &
                        dew_point_temperature, relative_humidity, cloudiness, air_density, solar_radiation, &
                        net_solar_radiation, long_wave_radiation, sensible_heat_flux, latent_heat_flux, &
                        sea_surface_temperature, sea_surface_temperature_available

      if (allocated(wx)) deallocate (wx)
      if (allocated(wy)) deallocate (wy)
      if (allocated(wdsu)) deallocate (wdsu)
      if (allocated(wdsu_x)) deallocate (wdsu_x)
      if (allocated(wdsu_y)) deallocate (wdsu_y)
      if (allocated(ec_pwxwy_x)) deallocate (ec_pwxwy_x)
      if (allocated(ec_pwxwy_y)) deallocate (ec_pwxwy_y)
      if (allocated(ec_pwxwy_c)) deallocate (ec_pwxwy_c)
      if (allocated(ec_charnock)) deallocate (ec_charnock)
      if (allocated(wcharnock%values)) deallocate (wcharnock%values)
      if (allocated(air_pressure)) deallocate (air_pressure)
      if (allocated(pseudo_air_pressure)) deallocate (pseudo_air_pressure)
      if (allocated(water_level_correction)) deallocate (water_level_correction)
      if (allocated(rain)) deallocate (rain)
      if (allocated(qext)) deallocate (qext)
      if (allocated(air_temperature)) deallocate (air_temperature)
      if (allocated(dew_point_temperature)) deallocate (dew_point_temperature)
      if (allocated(relative_humidity)) deallocate (relative_humidity)
      if (allocated(cloudiness)) deallocate (cloudiness)
      if (allocated(air_density)) deallocate (air_density)
      if (allocated(solar_radiation)) deallocate (solar_radiation)
      if (allocated(net_solar_radiation)) deallocate (net_solar_radiation)
      if (allocated(long_wave_radiation)) deallocate (long_wave_radiation)
      if (allocated(sensible_heat_flux)) deallocate (sensible_heat_flux)
      if (allocated(latent_heat_flux)) deallocate (latent_heat_flux)
      if (allocated(xu)) deallocate (xu)
      if (allocated(yu)) deallocate (yu)
      call teardown_minimal_grid()
      if (allocated(sea_surface_temperature)) deallocate (sea_surface_temperature)
      sea_surface_temperature_available = .false.
      lnx = 0
      ndxi = 0
   end subroutine release_scalar_meteo_arrays

end module test_init_spatial_fields_integration
