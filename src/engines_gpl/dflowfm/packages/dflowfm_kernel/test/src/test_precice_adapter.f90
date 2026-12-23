module m_test_precice_adapter
   use assertions_gtest
   use precision, only: dp
   use precision_basics, only: comparereal
   use m_missing, only: dmiss
   use m_alloc, only: realloc
   use m_network_helpers, only: t_grid_helper

   implicit none
contains

   !$gtest
   !> The complete declaration snapshot is available before constructing an FM model.
   subroutine test_precice_capability_declarations() bind(C)
      use fm_precice_adapter, only: get_capabilities
      use precice_adapter_capabilities, only: mesh_t, quantity_t, DIRECTION_READ, DIRECTION_WRITE
      type(mesh_t), dimension(:), allocatable :: meshes
      type(quantity_t), dimension(:), allocatable :: quantities
      integer :: i

      call get_capabilities(meshes, quantities)
      call f90_expect_eq(size(meshes), 3, 'All declared meshes, including 3D without a loaded model')
      call f90_expect_eq(size(quantities), 43, 'All declared quantity and mesh exchanges')
      call f90_expect_false(any(quantities%is_active), 'Declarations are independent of coupling profiles')
      call f90_expect_false(any(meshes%is_active), 'Mesh declarations are independent of coupling profiles')
      call f90_expect_eq(count(quantities%standard_name == 'C01' .and. quantities%direction == DIRECTION_WRITE .and. &
         quantities%mesh_name == 'fm_flow_cells_3d'), 1, 'C01 is written on the 3D mesh')
      call f90_expect_eq(count(quantities%standard_name == 'C01' .and. quantities%direction == DIRECTION_READ .and. &
         quantities%mesh_name == 'sources_sinks_nodes'), 1, 'C01 is read on the source/sink mesh')
      call f90_expect_eq(count(quantities%standard_name == 'C10'), 2, 'Last constituent has both directions')
      do i = 1, size(quantities)
         call f90_expect_true(any(meshes%name == quantities(i)%mesh_name), 'Every quantity references a declared mesh')
         call f90_expect_true(quantities(i)%direction == DIRECTION_READ .or. quantities(i)%direction == DIRECTION_WRITE, &
                              'Every quantity has a direction')
      end do
      call f90_expect_eq(count(quantities%mesh_name == 'fm_flow_cells' .and. quantities%direction == DIRECTION_READ), &
                         8, 'All declared 2D wave-read exchanges are exported')
      call f90_expect_false(meshes(3)%provided, 'Source/sink mesh is peer-provided')
   end subroutine test_precice_capability_declarations

   !$gtest
   !> Every quantity in the adapter's declaration container must be part of the capability export.
   !! The container holds only `quantity_t` components, so its storage can be viewed as an array of them.
   !! A quantity added to `quantities_t` but missing in `get_capabilities` fails this test.
   subroutine test_precice_capabilities_cover_all_declared_quantities() bind(C)
      use fm_precice_adapter, only: get_capabilities, quantities_t
      use precice_adapter_capabilities, only: mesh_t, quantity_t
      type(quantities_t) :: container
      type(quantity_t) :: element
      type(quantity_t), dimension(:), allocatable :: declared
      type(quantity_t), dimension(:), allocatable :: exported
      type(mesh_t), dimension(:), allocatable :: meshes
      integer :: i

      call f90_expect_eq(modulo(storage_size(container), storage_size(element)), 0, &
                         'The container must hold only quantity_t components')
      declared = transfer(container, [element])
      call get_capabilities(meshes, exported)

      call f90_expect_eq(size(exported), size(declared), 'Every declared quantity is exported')
      do i = 1, size(declared)
         call f90_expect_eq(count(exported%standard_name == declared(i)%standard_name .and. &
                                  exported%mesh_name == declared(i)%mesh_name .and. &
                                  exported%direction == declared(i)%direction), 1, &
                            'Declared quantity is exported exactly once')
      end do
   end subroutine test_precice_capabilities_cover_all_declared_quantities

   !$gtest
   !> An inactive quantity is not requested from preCICE: the buffer is untouched and no participant is needed.
   subroutine test_inactive_quantity_is_not_read() bind(C)
      use fm_precice_adapter, only: precice_adapter_read_quantity
      use precice_adapter_capabilities, only: quantity_t, DIRECTION_READ
      use, intrinsic :: iso_c_binding, only: c_int
      type(quantity_t) :: quantity
      integer(kind=c_int), dimension(2) :: vertex_ids
      real(kind=dp), dimension(2) :: values

      quantity = quantity_t(standard_name='sinks_x', mesh_name='sources_sinks_nodes', direction=DIRECTION_READ)
      call f90_expect_false(quantity%is_active, 'Quantities are inactive by default')
      vertex_ids = [0_c_int, 1_c_int]
      values = [1.0_dp, 2.0_dp]

      call precice_adapter_read_quantity('sources_sinks_nodes', vertex_ids, quantity, 0.0_dp, values)

      call f90_expect_near(values, [1.0_dp, 2.0_dp], 1.0e-12_dp, 'Inactive quantity leaves its buffer untouched')
   end subroutine test_inactive_quantity_is_not_read

   !$gtest
   !> The received constituent buffer is resized with the source/sink mesh and released at finalization.
   subroutine test_constituent_read_buffer_lifecycle() bind(C)
      use fm_precice_adapter, only: precice_adapter_t, precice_adapter_allocate_read_arrays
      type(precice_adapter_t) :: adapter

      call precice_adapter_allocate_read_arrays(adapter, 2)
      if (.not. f90_assert_true(allocated(adapter%sources_sinks_constituents), 'Read buffer is allocated')) then
         return
      end if
      call f90_expect_eq(size(adapter%sources_sinks_constituents, 1), 10, 'Buffer has all constituent slots')
      call f90_expect_eq(size(adapter%sources_sinks_constituents, 2), 2, 'Buffer matches source/sink mesh')
      call precice_adapter_allocate_read_arrays(adapter, 1)
      call f90_expect_eq(size(adapter%sources_sinks_constituents, 2), 1, 'Buffer follows mesh resizing')
      call adapter%finalize()
      call f90_expect_false(allocated(adapter%sources_sinks_constituents), 'Finalization releases the read buffer')
   end subroutine test_constituent_read_buffer_lifecycle

   !$gtest
   !> Restart initialization must fail without creating or finalizing a preCICE participant.
   subroutine test_precice_restart_initialization_failure() bind(C)
      use fm_precice_adapter, only: precice_adapter_t
      use m_unstruc_model_data, only: md_restartfile
      use MessageHandling, only: SetMessageHandling, mess_level_count, LEVEL_ERROR, LEVEL_FATAL

      type(precice_adapter_t) :: adapter
      character(len=len(md_restartfile)) :: saved_restartfile
      logical :: success

      saved_restartfile = md_restartfile
      md_restartfile = 'restart.nc'
      call SetMessageHandling(write2screen=.false., reset_counters=.true.)
      call adapter%initialize(success)
      call f90_expect_false(success, "Restart initialization must fail")
      call f90_expect_eq(mess_level_count(LEVEL_ERROR), 1, "Restart initialization must report the error")
      call adapter%finalize()
      call adapter%finalize()
      call f90_expect_eq(mess_level_count(LEVEL_FATAL), 0, "Cleanup must not report a fatal error")
      md_restartfile = saved_restartfile
   end subroutine test_precice_restart_initialization_failure

   !$gtest
   !> A missing coupling value must not reuse a value from the preceding argument.
   subroutine test_precice_missing_coupling_value() bind(C)
      use m_commandline_option, only: read_commandline_option, MAXOPTLEN, MAXKEYLEN, MAXKEYS, MAXSTRLEN

      character(len=MAXOPTLEN) :: option
      character(len=MAXKEYLEN), dimension(MAXKEYS) :: keys
      character(len=MAXSTRLEN), dimension(MAXKEYS) :: values
      integer, dimension(MAXKEYS) :: integer_values
      integer :: number_of_keys

      call read_commandline_option('--precice:coupling=d-waves', option, number_of_keys, keys, integer_values, values)
      call read_commandline_option('--precice:coupling', option, number_of_keys, keys, integer_values, values)
      call f90_expect_eq(number_of_keys, 1, "Missing value still identifies the coupling key")
      call f90_expect_streq(trim(values(1)), "", "Missing value must not retain the preceding value")
   end subroutine test_precice_missing_coupling_value

   !$gtest
   !> Participant selections resolve capabilities and clear capabilities from the preceding coupling.
   subroutine test_precice_coupling_profiles() bind(C)
      use m_precice_coupling_settings, only: precice_coupling_settings_t, resolve_precice_coupling

      type(precice_coupling_settings_t) :: settings
      character(len=7), dimension(5), parameter :: couplings = &
         [character(len=7) :: 'c-sumo', 'd-waves', 'none', 'd-waves', 'c-sumo']
      logical, dimension(5), parameter :: exchange_flow = [.true., .false., .false., .false., .true.]
      logical, dimension(5), parameter :: skip_com_file = [.false., .true., .false., .true., .false.]
      integer :: i
      logical :: success

      call f90_expect_false(settings%write_2d_flow, "Default does not write 2D fields")
      call f90_expect_false(settings%write_wave_2d_flow, "Default does not write wave 2D fields")
      call f90_expect_false(settings%write_3d_flow, "Default does not write 3D fields")
      call f90_expect_false(settings%read_sources_sinks, "Default does not read source/sink forcing")
      call f90_expect_false(settings%skip_wave_com_file, "Default preserves wave COM-file input")

      do i = 1, size(couplings)
         settings%write_wave_2d_flow = .true.
         call resolve_precice_coupling(trim(couplings(i)), settings, success)
         call f90_expect_true(success, "Supported coupling")
         call f90_expect_eq(settings%write_2d_flow, exchange_flow(i), "Coupling selects 2D writing")
         call f90_expect_false(settings%write_wave_2d_flow, "Coupling disables wave 2D writing")
         call f90_expect_eq(settings%write_3d_flow, exchange_flow(i), "Coupling selects 3D writing")
         call f90_expect_eq(settings%read_sources_sinks, exchange_flow(i), "Coupling selects source/sink reading")
         call f90_expect_eq(settings%skip_wave_com_file, skip_com_file(i), "Coupling selects COM-file handling")
      end do
   end subroutine test_precice_coupling_profiles

   !$gtest
   !> Invalid or missing coupling selections report an error without replacing valid settings.
   subroutine test_precice_invalid_coupling() bind(C)
      use m_precice_coupling_settings, only: precice_coupling_settings_t, resolve_precice_coupling
      use MessageHandling, only: SetMessageHandling, mess_level_count, LEVEL_ERROR

      type(precice_coupling_settings_t) :: settings
      logical :: success

      call resolve_precice_coupling('c-sumo', settings, success)
      call SetMessageHandling(write2screen=.false., reset_counters=.true.)
      call resolve_precice_coupling('', settings, success)
      call f90_expect_false(success, "Missing coupling value must fail")
      call resolve_precice_coupling('unsupported', settings, success)
      call f90_expect_false(success, "Unknown coupling value must fail")
      call f90_expect_eq(mess_level_count(LEVEL_ERROR), 2, "Both invalid selections must report an error")
      call f90_expect_true(settings%write_2d_flow, "Invalid selection preserves 2D writing")
      call f90_expect_false(settings%write_wave_2d_flow, "Invalid selection preserves wave 2D writing")
      call f90_expect_true(settings%write_3d_flow, "Invalid selection preserves 3D writing")
      call f90_expect_true(settings%read_sources_sinks, "Invalid selection preserves source/sink reading")
      call f90_expect_false(settings%skip_wave_com_file, "Invalid selection preserves COM-file handling")
   end subroutine test_precice_invalid_coupling

   !$gtest
   !> Field writing and source/sink reading can be enabled independently, with all disabled by default.
   subroutine test_precice_builder_independent_exchange_flags() bind(C)
      use fm_precice_adapter_builder, only: precice_adapter_builder_t
      use fm_precice_adapter, only: precice_adapter_t
      use precice_adapter_facade, only: precice_adapter_interface_t
      use m_precice_coupling_settings, only: precice_coupling_settings_t
      use m_source_sink, only: source_sinks

      type(precice_adapter_builder_t) :: builder
      class(precice_adapter_interface_t), pointer :: built_adapter
      integer :: flags
      logical :: write_2d_flow
      logical :: write_wave_2d_flow
      logical :: write_3d_flow
      logical :: read_sources_sinks
      integer :: saved_num_total
      integer :: saved_num_nearfield

      call builder%set_config_file("precice_config.xml")
      call builder%set_name("fm")
      call builder%set_cell_center_mesh_2d("fm_flow_cells", 1, [1.0_dp], [2.0_dp])
      saved_num_total = source_sinks%num_total
      saved_num_nearfield = source_sinks%num_nearfield

      do flags = 0, 15
         write_2d_flow = btest(flags, 0)
         write_3d_flow = btest(flags, 1)
         read_sources_sinks = btest(flags, 2)
         write_wave_2d_flow = btest(flags, 3)
         if (flags /= 0) then
            call builder%set_settings(precice_coupling_settings_t(write_2d_flow=write_2d_flow, &
                                                                write_wave_2d_flow=write_wave_2d_flow, &
                                                                write_3d_flow=write_3d_flow, &
                                                                read_sources_sinks=read_sources_sinks))
         end if
         if (write_3d_flow) then
            call builder%set_cell_center_mesh_3d("fm_flow_cells_3d", 1, 0, [1.0_dp], [2.0_dp], [0.0_dp])
         end if
         if (read_sources_sinks) then
            call builder%set_sources_sinks_mesh_name("sources_sinks_nodes")
         end if
         built_adapter => builder%build()
         select type (built_adapter)
         type is (precice_adapter_t)
            call f90_expect_eq(built_adapter%quantities%s1%is_active, &
                               write_2d_flow .or. write_wave_2d_flow, "Water level exchange")
            call f90_expect_eq(built_adapter%quantities%bl%is_active, &
                               write_2d_flow .or. write_wave_2d_flow, "Bed level exchange")
            call f90_expect_eq(built_adapter%quantities%flow_velocity_2d%is_active, &
                               write_wave_2d_flow, "2D velocity exchange")
            call f90_expect_eq(built_adapter%quantities%depth_averaged_flow_velocity_2d%is_active, &
                               write_wave_2d_flow, "Depth-averaged velocity exchange")
            call f90_expect_eq(built_adapter%quantities%wind_velocity_2d%is_active, &
                               write_wave_2d_flow, "Wind velocity exchange")
            call f90_expect_eq(built_adapter%quantities%vegetation_density%is_active, &
                               write_wave_2d_flow, "Vegetation density exchange")
            call f90_expect_eq(built_adapter%quantities%vegetation_diameter%is_active, &
                               write_wave_2d_flow, "Vegetation diameter exchange")
            call f90_expect_eq(built_adapter%quantities%vegetation_height%is_active, &
                               write_wave_2d_flow, "Vegetation height exchange")
            call f90_expect_eq(built_adapter%quantities%rho%is_active, write_3d_flow, "Density exchange")
            call f90_expect_eq(built_adapter%quantities%flow_velocity_3d%is_active, write_3d_flow, "Velocity exchange")
            call f90_expect_true(all(built_adapter%quantities%constituent_writes%is_active .eqv. write_3d_flow), &
                                 "Constituent writes")
            call f90_expect_true(all(built_adapter%quantities%constituent_reads%is_active .eqv. read_sources_sinks), &
                                 "Constituent reads")
            call f90_expect_eq(built_adapter%settings%read_sources_sinks, read_sources_sinks, "Source/sink reading")
            call f90_expect_eq(built_adapter%quantities%sources_sinks_discharge%is_active, read_sources_sinks, "Discharge exchange")
            call f90_expect_eq(allocated(built_adapter%cell_center_mesh_3d_name), write_3d_flow, "3D mesh only for 3D writing")
            call f90_expect_eq(allocated(built_adapter%cell_center_mesh_coordinates_3d), write_3d_flow, "3D coordinates only for 3D writing")
            call f90_expect_eq(allocated(built_adapter%sources_sinks_mesh_name), read_sources_sinks, "Mesh only for source/sink reading")
            call f90_expect_false(built_adapter%quantities%wave_force%is_active, "Wave field exchange is not implemented")
            if (.not. read_sources_sinks) then
               call built_adapter%read_data()
               call f90_expect_false(allocated(built_adapter%sources_sinks_discharge), "No source/sink data is read")
               call f90_expect_eq(source_sinks%num_total, saved_num_total, "Conventional sources/sinks are unchanged")
               call f90_expect_eq(source_sinks%num_nearfield, saved_num_nearfield, "Nearfield sources/sinks are unchanged")
            end if
         class default
            call f90_expect_true(.false., "Builder must create an FM adapter")
         end select
         deallocate (built_adapter)
      end do
   end subroutine test_precice_builder_independent_exchange_flags

   ! Helper function copied from m_test_getprof_1d
   ! TODO: move to helper module?
   subroutine disable_timers_logging_and_mpi()
      use Timers, only: timini, timon
      use m_partitioninfo, only: jampi
      use MessageHandling, only: SetMessageHandling

      call timini() ! Initialize timers (otherwise `flow_geominit` crashes)
      timon = .false. ! Disable timers because we're running unit tests.
      jampi = 0 ! Disable MPI because we're running unit tests.
      call SetMessageHandling(write2screen=.false.) ! Disable logging.
   end subroutine

   ! Helper function copied from test_pol_to_cellmask
   ! TODO: move to helper module?
   subroutine cleanup_netcells()
      use network_data, only: netcell, xk, yk
      integer :: i
      if (allocated(netcell)) then
         do i = 1, size(netcell)
            if (allocated(netcell(i)%nod)) then
               deallocate (netcell(i)%nod)
            end if
         end do
         deallocate (netcell)
      end if
      if (allocated(xk)) then
         deallocate (xk)
      end if
      if (allocated(yk)) then
         deallocate (yk)
      end if

   end subroutine cleanup_netcells

   !$gtest
   !> Check that the bottom mesh slot uses the first physical FM layer and its bed interface.
   subroutine test_mesh_zcoords_bottom_layer_offset() bind(C)
      use m_flow, only: kmx, kbot, ktop, laydefnr, laytyp, laymx, nlaybn, nrlayn, LAYTP_Z
      use fm_precice_adapter_utils, only: set_cell_center_mesh_zcoords

      ! Entry 1 is a dummy FM prefix value; entries 2:7 are the bed-to-surface interfaces.
      real(kind=dp), dimension(7), parameter :: fm_interface_levels = [1000.0_dp, -10.0_dp, -8.0_dp, -6.0_dp, -4.0_dp, -2.0_dp, 0.0_dp]
      real(kind=dp), dimension(6), parameter :: expected = [-999.0_dp, -9.0_dp, -7.0_dp, -5.0_dp, -3.0_dp, -1.0_dp]
      real(kind=dp), dimension(18) :: coordinates

      kmx = 6
      call realloc(kbot, 1)
      call realloc(ktop, 1)
      call realloc(laydefnr, 1)
      call realloc(laytyp, 1)
      call realloc(laymx, 1)
      call realloc(nlaybn, 1)
      call realloc(nrlayn, 1)
      kbot(1) = 3
      ktop(1) = 7
      laydefnr(1) = 1
      laytyp(1) = LAYTP_Z
      laymx(1) = kmx
      nlaybn(1) = 2
      nrlayn(1) = 5
      coordinates = 123.0_dp ! Dummy value indicating uninitialized values

      call set_cell_center_mesh_zcoords(1, kmx, fm_interface_levels, coordinates)

      call f90_expect_near(coordinates(6), -9.0_dp, 1e-12_dp, "Bottom slot must average interfaces at (kbot - 1) and kbot")
      call f90_expect_near(coordinates(3::3), expected, 1e-12_dp, "Z coordinates must use the bottom layer slot offset")
   end subroutine test_mesh_zcoords_bottom_layer_offset

   !$gtest
   !> Check that a layer count smaller than the bottom slot does not invalidate the physical layers.
   subroutine test_mesh_zcoords_layer_count_not_top_slot() bind(C)
      use m_flow, only: kmx, kbot, ktop, laydefnr, laytyp, laymx, nlaybn, nrlayn, LAYTP_Z
      use fm_precice_adapter_utils, only: set_cell_center_mesh_zcoords

      ! Entry 1 is a dummy FM prefix value; entries 2:5 are the bed-to-surface interfaces.
      real(kind=dp), dimension(5), parameter :: fm_interface_levels = [1000.0_dp, -6.0_dp, -4.0_dp, -2.0_dp, 0.0_dp]
      real(kind=dp), dimension(6), parameter :: expected = [-999.0_dp, -999.0_dp, -999.0_dp, -5.0_dp, -3.0_dp, -1.0_dp]
      real(kind=dp), dimension(18) :: coordinates

      kmx = 6
      call realloc(kbot, 1)
      call realloc(ktop, 1)
      call realloc(laydefnr, 1)
      call realloc(laytyp, 1)
      call realloc(laymx, 1)
      call realloc(nlaybn, 1)
      call realloc(nrlayn, 1)
      kbot(1) = 3
      ktop(1) = 5
      laydefnr(1) = 1
      laytyp(1) = LAYTP_Z
      laymx(1) = kmx
      nlaybn(1) = 4
      nrlayn(1) = 3
      coordinates = 123.0_dp ! Dummy value indicating uninitialized values

      call set_cell_center_mesh_zcoords(1, kmx, fm_interface_levels, coordinates)

      call f90_expect_near(coordinates(3::3), expected, 1e-12_dp, "Three physical layers must occupy slots four through six")
   end subroutine test_mesh_zcoords_layer_count_not_top_slot

   !$gtest
   !> Check that allocated layer slots above the current wet top retain the invalid-coordinate sentinel.
   subroutine test_mesh_zcoords_inactive_top_layers() bind(C)
      use m_flow, only: kmx, kbot, ktop, laydefnr, laytyp, laymx, nlaybn, nrlayn, LAYTP_Z
      use fm_precice_adapter_utils, only: set_cell_center_mesh_zcoords

      ! Entry 1 is a dummy FM prefix value; entries 2:4 are physical interfaces and 5:6 collapse at the surface.
      real(kind=dp), dimension(6), parameter :: fm_interface_levels = [1000.0_dp, -4.0_dp, -2.0_dp, 0.0_dp, 0.0_dp, 0.0_dp]
      real(kind=dp), dimension(4), parameter :: expected = [-3.0_dp, -1.0_dp, -999.0_dp, -999.0_dp]
      real(kind=dp), dimension(12) :: coordinates

      kmx = 4
      call realloc(kbot, 1)
      call realloc(ktop, 1)
      call realloc(laydefnr, 1)
      call realloc(laytyp, 1)
      call realloc(laymx, 1)
      call realloc(nlaybn, 1)
      call realloc(nrlayn, 1)
      kbot(1) = 3
      ktop(1) = 4
      laydefnr(1) = 1
      laytyp(1) = LAYTP_Z
      laymx(1) = kmx
      nlaybn(1) = 1
      nrlayn(1) = 4
      coordinates = 123.0_dp

      call set_cell_center_mesh_zcoords(1, kmx, fm_interface_levels, coordinates)

      call f90_expect_near(coordinates(3::3), expected, 1e-12_dp, "Slots above ktop must remain invalid despite allocated interfaces")
   end subroutine test_mesh_zcoords_inactive_top_layers

   !$gtest
   !> Check that a 2D model (no layers) leaves the empty 3D mesh untouched and does not need the layer administration.
   subroutine test_mesh_3d_without_layers() bind(C)
      use fm_precice_adapter_utils, only: pack_cell_center_mesh_data, set_cell_center_mesh_zcoords

      real(kind=dp), dimension(3) :: flow_values = [1.0_dp, 2.0_dp, 3.0_dp]
      real(kind=dp), dimension(0) :: mesh_values
      real(kind=dp), dimension(0) :: coordinates

      ! The layer arrays (laydefnr, laytyp) are not allocated: accessing them would crash.
      call set_cell_center_mesh_zcoords(3, 0, flow_values, coordinates)
      call pack_cell_center_mesh_data(3, 0, flow_values, mesh_values)

      call f90_expect_eq(size(coordinates), 0, "A 2D model has an empty 3D mesh")
      call f90_expect_eq(size(mesh_values), 0, "A 2D model has an empty 3D mesh")
   end subroutine test_mesh_3d_without_layers

   !$gtest
   subroutine test_pack_3d_sigma_fields() bind(C)
      use m_flow, only: kmx, kbot, ktop, laydefnr, laytyp, laymx, LAYTP_SIGMA
      use fm_precice_adapter_utils, only: pack_cell_center_mesh_data

      real(kind=dp), dimension(10) :: flow_values
      real(kind=dp), dimension(6) :: scalar_values
      real(kind=dp), dimension(18) :: vector_values
      real(kind=dp), dimension(6), parameter :: expected = [104.0_dp, 105.0_dp, 106.0_dp, 108.0_dp, 109.0_dp, 110.0_dp]
      integer :: i

      kmx = 3
      call realloc(kbot, 2)
      call realloc(ktop, 2)
      call realloc(laydefnr, 2)
      call realloc(laytyp, 1)
      call realloc(laymx, 1)
      kbot = [4, 8]
      ktop = [6, 10]
      laydefnr = 1
      laytyp(1) = LAYTP_SIGMA
      laymx(1) = kmx
      flow_values = [(100.0_dp + real(i, dp), i=1, 10)]

      call pack_cell_center_mesh_data(2, kmx, flow_values, scalar_values)
      call f90_expect_near(scalar_values, expected, 1e-12_dp, "Exclude 2D prefix and column ghosts")

      call pack_cell_center_mesh_data(2, kmx, flow_values, vector_values(1::3))
      call pack_cell_center_mesh_data(2, kmx, 2.0_dp * flow_values, vector_values(2::3))
      call pack_cell_center_mesh_data(2, kmx, 3.0_dp * flow_values, vector_values(3::3))
      call f90_expect_near(vector_values(1::3), expected, 1e-12_dp, "Packed x velocity")
      call f90_expect_near(vector_values(2::3), 2.0_dp * expected, 1e-12_dp, "Packed y velocity")
      call f90_expect_near(vector_values(3::3), 3.0_dp * expected, 1e-12_dp, "Packed z velocity")
   end subroutine test_pack_3d_sigma_fields

   !$gtest
   subroutine test_pack_3d_inactive_layers() bind(C)
      use m_flow, only: kmx, kbot, ktop, laydefnr, laytyp, laymx, nlaybn, nrlayn, LAYTP_Z
      use fm_precice_adapter_utils, only: pack_cell_center_mesh_data, set_cell_center_mesh_zcoords

      real(kind=dp), dimension(8) :: flow_values
      real(kind=dp), dimension(8) :: mesh_values
      real(kind=dp), dimension(24) :: coordinates
      real(kind=dp), dimension(8), parameter :: expected = [0.0_dp, 0.0_dp, 4.0_dp, 5.0_dp, &
                                                          0.0_dp, 7.0_dp, 8.0_dp, 0.0_dp]
      real(kind=dp), dimension(8), parameter :: expected_z = [-999.0_dp, -999.0_dp, 3.5_dp, 4.5_dp, &
                                                            -999.0_dp, 6.5_dp, 7.5_dp, -999.0_dp]
      integer :: i

      kmx = 4
      call realloc(kbot, 2)
      call realloc(ktop, 2)
      call realloc(laydefnr, 2)
      call realloc(laytyp, 1)
      call realloc(laymx, 1)
      call realloc(nlaybn, 2)
      call realloc(nrlayn, 2)
      kbot = [4, 7]
      ktop = [5, 8]
      laydefnr = 1
      laytyp(1) = LAYTP_Z
      laymx(1) = kmx
      nlaybn = [3, 2]
      nrlayn = [2, 3]
      flow_values = [(real(i, dp), i=1, 8)]
      mesh_values = -1.0_dp
      coordinates = 0.0_dp

      call pack_cell_center_mesh_data(2, kmx, flow_values, mesh_values)
      call set_cell_center_mesh_zcoords(2, kmx, flow_values, coordinates)
      call f90_expect_near(mesh_values, expected, 1e-12_dp, "Only active z-layers receive data")
      call f90_expect_near(coordinates(3::3), expected_z, 1e-12_dp, "Coordinates and data use the same layer slots")
   end subroutine test_pack_3d_inactive_layers

   !$gtest
   subroutine test_pack_top_layer_3d() bind(C)
      use m_flow, only: kmx, kbot, ktop
      use fm_precice_adapter_utils, only: pack_top_layer_mesh_data

      real(kind=dp), dimension(8) :: flow_values
      real(kind=dp), dimension(2) :: mesh_values
      real(kind=dp), dimension(2), parameter :: expected = [106.0_dp, 108.0_dp]
      integer :: i

      kmx = 3
      call realloc(kbot, 2)
      call realloc(ktop, 2)
      kbot = [4, 7]
      ktop = [6, 8]
      flow_values = [(100.0_dp + real(i, dp), i=1, 8)]

      call pack_top_layer_mesh_data(2, flow_values, mesh_values)
      call f90_expect_near(mesh_values, expected, 1e-12_dp, "Top layer per 2D cell")
   end subroutine test_pack_top_layer_3d

   !$gtest
   subroutine test_pack_top_layer_2d() bind(C)
      use m_flow, only: kmx
      use fm_precice_adapter_utils, only: pack_top_layer_mesh_data

      real(kind=dp), dimension(3) :: flow_values
      real(kind=dp), dimension(3) :: mesh_values
      real(kind=dp), dimension(3), parameter :: expected = [1.0_dp, 2.0_dp, 3.0_dp]

      kmx = 0
      flow_values = expected

      call pack_top_layer_mesh_data(3, flow_values, mesh_values)
      call f90_expect_near(mesh_values, expected, 1e-12_dp, "For kmx == 0 the top layer is the 2D cell itself")
   end subroutine test_pack_top_layer_2d

   !$gtest
   subroutine test_adapter_add_to_fm_administration() bind(C)
      call check_adapter_add_to_fm_administration(initialize_administration=.true.)
   end subroutine test_adapter_add_to_fm_administration

   !$gtest
   !> Check that preCICE can add the first sources/sinks to a model without conventional sources/sinks.
   subroutine test_adapter_add_to_uninitialized_fm_administration() bind(C)
      call check_adapter_add_to_fm_administration(initialize_administration=.false.)
   end subroutine test_adapter_add_to_uninitialized_fm_administration

   !> Exercise source/sink registration with or without an initialized FM administration.
   subroutine check_adapter_add_to_fm_administration(initialize_administration)
      use m_flow_geominit, only: flow_geominit
      use m_cellmask_from_polygon_set, only: t_netcell_set
      use fm_precice_adapter
      use m_source_sink, only: SourceSinks, source_sinks, source_sink_all_discharges, FLOWCELL_SINK, FLOWCELL_SOURCE, SINK_SIDE, SOURCE_SIDE
      use m_alloc, only: realloc
      use m_resetfullflowmodel, only: resetfullflowmodel
      use m_transport, only: numconst

      logical, intent(in) :: initialize_administration !< Whether conventional sources/sinks have initialized FM's administration.
      type(t_grid_helper) :: grid_helper
      type(precice_adapter_t) :: adapter
      type(t_netcell_set) :: netcell_cache
      integer :: expected_sink_cell
      integer :: expected_source_cell
      integer :: saved_numconst

      ! Setup grid
      call disable_timers_logging_and_mpi()
      call source_sinks%reset()
      saved_numconst = numconst
      numconst = 2
      if (initialize_administration) then
         call source_sinks%initialize(1)
      end if
      grid_helper = t_grid_helper()
      call grid_helper%make_square_grid( &
         bottom_left_x=0.0_dp, bottom_left_y=0.0_dp, side_length=10.0_dp, &
         rows=1, columns=2, array_size_margin=2 &
         )
      call flow_geominit(0)

      netcell_cache = t_netcell_set()
      expected_sink_cell = netcell_cache%find_netcell(5.0_dp, 5.0_dp)
      expected_source_cell = netcell_cache%find_netcell(15.0_dp, 7.0_dp)

      ! Setup adapter
      call precice_adapter_allocate_read_arrays(adapter, 1)
      adapter%vertex_ids_sources_sinks(1) = 123
      adapter%sinks_x(1) = 5.0
      adapter%sinks_y(1) = 5.0
      adapter%sinks_z_min(1) = -1.2
      adapter%sinks_z_max(1) = 3.4
      adapter%sources_x(1) = 15.0
      adapter%sources_y(1) = 7.0
      adapter%sources_z_min(1) = 5.6
      adapter%sources_z_max(1) = -7.8
      adapter%sources_sinks_discharge(1) = 9.10
      adapter%sources_velocity_magnitude(1) = 0.0_dp
      adapter%sources_velocity_direction(1) = 0.0_dp
      adapter%sources_sinks_constituents(:, 1) = 0.0_dp
      adapter%sources_sinks_constituents(1:2, 1) = [12.0_dp, 34.0_dp]

      ! Actual call to test
      call precice_adapter_add_to_fm_administration(adapter)
      
      ! Assertions
      if (.not. f90_assert_eq(source_sinks%num_total, 1, "Unexpected number of total source sinks")) then
         call cleanup_netcells()
         call precice_adapter_deallocate_read_arrays(adapter)
         call resetfullflowmodel()
         numconst = saved_numconst
         return
      end if
      call f90_expect_eq(source_sinks%num_nearfield, 1, "Unexpected number of nearfield source sinks")
      call f90_expect_streq(trim(source_sinks%name(1)), "preCICE_0123", "Unexpected name for source sink 1")
      call f90_expect_eq(source_sinks%indices(1, FLOWCELL_SINK), expected_sink_cell, "Unexpected indices(1,1) in source sinks")
      call f90_expect_near(source_sinks%z_bottom(1, SINK_SIDE), -1.2_dp, 1e-5_dp, "Unexpected z_bottom(1,1) in source sinks")
      call f90_expect_near(source_sinks%z_top(1, SINK_SIDE), 3.4_dp, 1e-5_dp, "Unexpected z_top(1,1) in source sinks")
      call f90_expect_eq(source_sinks%indices(1, FLOWCELL_SOURCE), expected_source_cell, "Unexpected indices(1,4) in source sinks")
      call f90_expect_near(source_sinks%z_bottom(1, SOURCE_SIDE), 5.6_dp, 1e-5_dp, "Unexpected z_bottom(1,2) in source sinks")
      call f90_expect_near(source_sinks%z_top(1, SOURCE_SIDE), -7.8_dp, 1e-5_dp, "Unexpected z_top(1,2) in source sinks")
      call f90_expect_near(source_sink_all_discharges(1, 1), 9.10_dp, 1e-5_dp, "Unexpected source_sink_all_discharges(1, 1) in source sinks")
      call f90_expect_near(source_sink_all_discharges(2:3, 1), [12.0_dp, 34.0_dp], 1e-12_dp, "Coupled constituents must be registered")

      ! Cleanup
      call cleanup_netcells()
      call precice_adapter_deallocate_read_arrays(adapter)
      call resetfullflowmodel()
      numconst = saved_numconst
   end subroutine check_adapter_add_to_fm_administration

end module m_test_precice_adapter
