!> @file adapter.F90
!! @brief preCICE adapter implementation for D-Flow FM.
!!
!! This module implements a concrete adapter that extends the
!! `precice_adapter_interface_t` and provides routines to construct,
!! initialize, read, write (which also advances) and finalize a preCICE coupling instance.
!! It also contains utilities to publish model quantities to preCICE meshes.
module fm_precice_adapter
   use precice_adapter_interface, only: precice_adapter_interface_t
   use precice_adapter_capabilities, only: mesh_t, quantity_t, write_capabilities, DIRECTION_READ, DIRECTION_WRITE
   use m_precice_coupling_settings, only: precice_coupling_settings_t
   use m_source_sink, only: source_sinks, source_sink_all_discharges, FLOWCELL_SINK, FLOWCELL_SOURCE, SINK_SIDE, SOURCE_SIDE
   use precision, only: dp
   use precision_basics, only: comparereal
   use m_mathconstants, only: degrad
   use, intrinsic :: iso_c_binding, only: c_int, c_char, c_double, c_null_char

   implicit none(type, external)

   private
   public :: precice_adapter_t
   public :: precice_adapter_add_to_fm_administration !> Needs to be public for unittesting
   public :: precice_adapter_deallocate_read_arrays !> Needs to be public for unittesting
   public :: precice_adapter_allocate_read_arrays !> Needs to be public for unittesting
   public :: precice_adapter_read_quantity !> Needs to be public for unittesting
   public :: quantities_t !> Needs to be public for unittesting
   public :: get_capabilities, export_capabilities
   public :: DEFAULT_PARTICIPANT_NAME, CELL_CENTER_MESH_2D, CELL_CENTER_MESH_3D, SOURCES_SINKS_MESH

   !> Default participant name used by runtime construction and capability export.
   character(len=*), parameter :: DEFAULT_PARTICIPANT_NAME = 'fm'

   !> Declared cell-center mesh for 2D fields.
   type(mesh_t), parameter :: CELL_CENTER_MESH_2D = mesh_t(name='fm_flow_cells', dimensions=2)
   !> Declared cell/layer mesh for 3D fields.
   type(mesh_t), parameter :: CELL_CENTER_MESH_3D = mesh_t(name='fm_flow_cells_3d', dimensions=3)
   !> Declared peer-provided source/sink mesh.
   type(mesh_t), parameter :: SOURCES_SINKS_MESH = &
      mesh_t(name='sources_sinks_nodes', dimensions=2, provided=.false.)

   !> Shared preCICE names for the constituent read and write declarations.
   type(quantity_t), parameter :: CONSTITUENT_QUANTITIES(*) = [ &
      quantity_t(standard_name='C01'), quantity_t(standard_name='C02'), &
      quantity_t(standard_name='C03'), quantity_t(standard_name='C04'), &
      quantity_t(standard_name='C05'), quantity_t(standard_name='C06'), &
      quantity_t(standard_name='C07'), quantity_t(standard_name='C08'), &
      quantity_t(standard_name='C09'), quantity_t(standard_name='C10')]

   !> Fixed number of declared constituents we communicate.
   integer, parameter :: NUM_COUPLED_CONSTITUENTS = size(CONSTITUENT_QUANTITIES)
   !> Constituent exchanges written on the 3D cell-center mesh.
   type(quantity_t), parameter :: CONSTITUENT_WRITES(*) = [ &
      (quantity_t(standard_name=CONSTITUENT_QUANTITIES(i)%standard_name, &
                  mesh_name=CELL_CENTER_MESH_3D%name, direction=DIRECTION_WRITE), integer :: i = 1, NUM_COUPLED_CONSTITUENTS)]
   !> Constituent exchanges read on the source/sink mesh.
   type(quantity_t), parameter :: CONSTITUENT_READS(*) = [ &
      (quantity_t(standard_name=CONSTITUENT_QUANTITIES(i)%standard_name, &
                  mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ), integer :: i = 1, NUM_COUPLED_CONSTITUENTS)]

   !> Container with all quantities used by the adapter.
   type :: quantities_t
      ! Writing
      type(quantity_t) :: bl = quantity_t(standard_name="sea_floor_depth_below_geoid", &
                                        mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: s1 = quantity_t(standard_name="sea_surface_height", &
                                         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: rho = quantity_t(standard_name="sea_water_potential_density", &
                                         mesh_name=CELL_CENTER_MESH_3D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: flow_velocity_3d = quantity_t(standard_name="flow_velocity_3d", &
                                                      mesh_name=CELL_CENTER_MESH_3D%name, direction=DIRECTION_WRITE)
      ! Writing (2D mesh)
      type(quantity_t) :: flow_velocity_2d = quantity_t(standard_name="sea_water_surface_velocity", &
                                                       mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: depth_averaged_flow_velocity_2d = quantity_t(standard_name="sea_water_depth_averaged_velocity", &
                                                                      mesh_name=CELL_CENTER_MESH_2D%name, &
                                                                      direction=DIRECTION_WRITE)
      type(quantity_t) :: wind_velocity_2d = quantity_t(standard_name="wind_velocity", &
                                                        mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: vegetation_density = quantity_t(standard_name="vegetation_stem_density", &
                                                          mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: vegetation_diameter = quantity_t(standard_name="vegetation_stem_diameter", &
                                                           mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: vegetation_height = quantity_t(standard_name="vegetation_stem_height", &
                                                         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_WRITE)
      ! Constituents (reading and writing)
      type(quantity_t), dimension(NUM_COUPLED_CONSTITUENTS) :: constituent_writes = CONSTITUENT_WRITES !< 3D writes.
      type(quantity_t), dimension(NUM_COUPLED_CONSTITUENTS) :: constituent_reads = CONSTITUENT_READS !< Source/sink reads.      ! Reading (sources/sinks)
      type(quantity_t) :: sinks_x = quantity_t(standard_name="sinks_x", &
                                               mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sinks_y = quantity_t(standard_name="sinks_y", &
                                               mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sinks_z_min = quantity_t(standard_name="sinks_z_min", &
                                                   mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sinks_z_max = quantity_t(standard_name="sinks_z_max", &
                                                   mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sources_x = quantity_t(standard_name="sources_x", &
                                                 mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sources_y = quantity_t(standard_name="sources_y", &
                                                 mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sources_z_min = quantity_t(standard_name="sources_z_min", &
                                                     mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sources_z_max = quantity_t(standard_name="sources_z_max", &
                                                     mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sources_sinks_discharge = quantity_t(standard_name="sources_sinks_discharge", &
                                                            mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sources_velocity_magnitude = quantity_t(standard_name="sources_velocity_magnitude", &
                                                               mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      type(quantity_t) :: sources_velocity_direction = quantity_t(standard_name="sources_velocity_direction", &
                                                               mesh_name=SOURCES_SINKS_MESH%name, direction=DIRECTION_READ)
      ! Reading from 2d mesh
      ! wave_significant_height and from_direction are combined into a vector, so that preCICE remapping will not break the relationship between them.
      type(quantity_t) :: wave_significant_height_vector_from_direction = &
         quantity_t(standard_name="wave_significant_height_vector_from_direction", &
                    mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_READ)
      type(quantity_t) :: wave_estimated_peak_period = quantity_t(standard_name="wave_estimated_peak_period", &
         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_READ)
      type(quantity_t) :: wave_force = quantity_t(standard_name="wave_force", &
         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_READ)
      ! sbxwav/sbywav (vector, no STD name)
      type(quantity_t) :: wave_forcing_term_in_water_body = quantity_t(standard_name="wave_forcing_term_in_water_body", &
         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_READ)
      ! mxwav/mywav (vector, no STD name)
      type(quantity_t) :: wave_mass_flux = quantity_t(standard_name="wave_mass_flux", &
         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_READ)
      ! uorbwav (no STD name)
      type(quantity_t) :: wave_orbital_velocity = quantity_t(standard_name="wave_orbital_velocity", &
         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_READ)
      ! dsurf (dissipation due to breaking at the free surface) and dwcap (dissipation due to white capping)
      type(quantity_t) :: wave_dissipation_surface_breaking = quantity_t(standard_name="wave_dissipation_surface_breaking", &
         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_READ)
      type(quantity_t) :: wave_dissipation_whitecapping = quantity_t(standard_name="wave_dissipation_whitecapping", &
         mesh_name=CELL_CENTER_MESH_2D%name, direction=DIRECTION_READ)
   end type quantities_t

   !> Concrete preCICE adapter implementation.
   !! Extends `precice_adapter_interface_t`.
   type, extends(precice_adapter_interface_t) :: precice_adapter_t
      character(kind=c_char, len=:), allocatable :: config_file
      character(kind=c_char, len=:), allocatable :: name
      character(kind=c_char, len=:), allocatable :: cell_center_mesh_2d_name
      character(kind=c_char, len=:), allocatable :: cell_center_mesh_3d_name
      character(kind=c_char, len=:), allocatable :: sources_sinks_mesh_name
      type(precice_coupling_settings_t) :: settings !< Resolved coupling capabilities.
      type(quantities_t) :: quantities
      integer(kind=c_int), dimension(:), allocatable :: vertex_ids_2d
      integer(kind=c_int), dimension(:), allocatable :: vertex_ids_3d
      integer(kind=c_int), dimension(:), allocatable :: vertex_ids_sources_sinks
      logical :: is_communicator_set = .false.
      logical :: participant_created = .false.
      integer(kind=c_int) :: communicator
      integer(kind=c_int) :: my_rank = 0_c_int
      integer(kind=c_int) :: number_of_ranks = 1_c_int
      real(kind=c_double), dimension(:), allocatable :: cell_center_mesh_coordinates_2d ! Mesh coordinates: x1,y1,x2,y2,...,xN,yN
      real(kind=c_double), dimension(:), allocatable :: cell_center_mesh_coordinates_3d ! Mesh coordinates: x1,y1,z1,x2,y2,z2,...,xN,yN,zN
      real(kind=c_double), dimension(:), allocatable :: sources_sinks_mesh_coordinates ! Mesh coordinates: x1,y1,x2,y2,...,xN,yN
      real(kind=c_double), dimension(4) :: sources_sinks_bounding_box ! [xmin, xmax, ymin, ymax]
      integer(kind=c_int) :: mesh_2d_size = 0_c_int ! Number of vertices in the mesh: N
      integer(kind=c_int) :: mesh_3d_size = 0_c_int ! Number of vertices in the 3D mesh: N*kmax
      integer(kind=c_int) :: mesh_sources_sinks_size = 0_c_int ! Number of vertices in the sources_sinks_mesh
      real(kind=c_double), dimension(:), allocatable :: sinks_x
      real(kind=c_double), dimension(:), allocatable :: sinks_y
      real(kind=c_double), dimension(:), allocatable :: sinks_z_min
      real(kind=c_double), dimension(:), allocatable :: sinks_z_max
      real(kind=c_double), dimension(:), allocatable :: sources_x
      real(kind=c_double), dimension(:), allocatable :: sources_y
      real(kind=c_double), dimension(:), allocatable :: sources_z_min
      real(kind=c_double), dimension(:), allocatable :: sources_z_max
      real(kind=c_double), dimension(:), allocatable :: sources_sinks_discharge
      real(kind=c_double), dimension(:), allocatable :: sources_velocity_magnitude
      real(kind=c_double), dimension(:), allocatable :: sources_velocity_direction
      real(kind=c_double), dimension(:, :), allocatable :: sources_sinks_constituents
      real(kind=dp) :: summed_time_progress = 0.0_dp !> Cumulative time progress since the last preCICE advance, used to determine the synchronization moment.
   contains
      procedure :: initialize => precice_adapter_initialize
      procedure :: check_sync_moment => precice_adapter_check_sync_moment
      procedure :: read_data => precice_adapter_read
      procedure :: write_data => precice_adapter_write
      procedure :: finalize => precice_adapter_finalize
   end type precice_adapter_t

   !> Constructor interface for `precice_adapter_t`.
   interface precice_adapter_t
      procedure :: precice_adapter_constructor
   end interface

contains

   !> Collect all declared exchanges, including those unavailable in a particular model.
   !! No model-dependent adapter or preCICE participant is constructed.
   subroutine get_capabilities(meshes, quantities)
      type(mesh_t), dimension(:), allocatable, intent(out) :: meshes !< Declared meshes.
      type(quantity_t), dimension(:), allocatable, intent(out) :: quantities !< Declared mesh/direction exchanges.
      type(quantities_t) :: declarations

      meshes = [CELL_CENTER_MESH_2D, CELL_CENTER_MESH_3D, SOURCES_SINKS_MESH]
      quantities = [declarations%bl, declarations%s1, declarations%rho, declarations%flow_velocity_3d, &
         declarations%flow_velocity_2d, declarations%depth_averaged_flow_velocity_2d, declarations%wind_velocity_2d, &
         declarations%vegetation_density, declarations%vegetation_diameter, declarations%vegetation_height, &
         declarations%constituent_writes, declarations%constituent_reads, declarations%sinks_x, declarations%sinks_y, &
         declarations%sinks_z_min, declarations%sinks_z_max, declarations%sources_x, declarations%sources_y, &
         declarations%sources_z_min, declarations%sources_z_max, declarations%sources_sinks_discharge, &
         declarations%sources_velocity_magnitude, declarations%sources_velocity_direction, &
         declarations%wave_significant_height_vector_from_direction, declarations%wave_estimated_peak_period, &
         declarations%wave_force, declarations%wave_forcing_term_in_water_body, declarations%wave_mass_flux, &
         declarations%wave_orbital_velocity, declarations%wave_dissipation_surface_breaking, &
         declarations%wave_dissipation_whitecapping]
   end subroutine get_capabilities

   !> Export all declarations and report IO errors without loading a model or starting preCICE.
   subroutine export_capabilities(filename, success)
      use, intrinsic :: iso_fortran_env, only: error_unit
      use dflowfm_version_module, only: dflowfm_version_id, getfullversionstring_dflowfm
      character(len=*), intent(in) :: filename !< Output JSON path.
      logical, intent(out) :: success !< Whether the snapshot was written.
      type(mesh_t), dimension(:), allocatable :: meshes
      type(quantity_t), dimension(:), allocatable :: quantities
      character(len=len(dflowfm_version_id)) :: version
      character(len=:), allocatable :: error_message

      call get_capabilities(meshes, quantities)
      call getfullversionstring_dflowfm(version)
      call write_capabilities(filename, DEFAULT_PARTICIPANT_NAME, trim(version), meshes, quantities, success, error_message)
      if (.not. success) then
         write (error_unit, '(a)') 'Cannot export preCICE capabilities to "'//filename//'": '//error_message
      end if
   end subroutine export_capabilities

   !===========================================================================
   !> Constructor for `precice_adapter_t`.
   !! Allocates and populates a new adapter instance with the provided settings and mesh coordinates.
   !! @return pointer to newly allocated `precice_adapter_t` instance.
   function precice_adapter_constructor(config_file, name, is_communicator_set, communicator, my_rank, number_of_ranks, cell_center_mesh_2d_name, cell_center_mesh_3d_name, &
                                        mesh_2d_size, mesh_3d_size, cell_center_mesh_coordinates_2d, cell_center_mesh_coordinates_3d, sources_sinks_mesh_name, &
                                        settings) result(adapter_instance)
      use precision, only: dp
      use, intrinsic :: iso_c_binding, only: c_int, c_char, c_double

      implicit none(type, external)

      character(kind=c_char, len=*), intent(in) :: config_file
      character(kind=c_char, len=*), intent(in) :: name
      logical, intent(in) :: is_communicator_set
      integer(kind=c_int), intent(in) :: communicator
      integer(kind=c_int), intent(in) :: my_rank
      integer(kind=c_int), intent(in) :: number_of_ranks
      character(kind=c_char, len=*), intent(in) :: cell_center_mesh_2d_name
      character(kind=c_char, len=:), allocatable, intent(in) :: cell_center_mesh_3d_name
      character(kind=c_char, len=:), allocatable, intent(in) :: sources_sinks_mesh_name !< Needed when reading source/sink forcing.
      integer(kind=c_int), intent(in) :: mesh_2d_size
      integer(kind=c_int), intent(in) :: mesh_3d_size
      real(kind=c_double), dimension(:), intent(in), allocatable :: cell_center_mesh_coordinates_2d
      real(kind=c_double), dimension(:), intent(in), allocatable :: cell_center_mesh_coordinates_3d
      type(precice_coupling_settings_t), intent(in) :: settings !< Resolved coupling capabilities.
      type(precice_adapter_t), pointer :: adapter_instance

      allocate (adapter_instance)
      adapter_instance%config_file = config_file
      adapter_instance%name = name
      adapter_instance%is_communicator_set = is_communicator_set
      adapter_instance%my_rank = my_rank
      adapter_instance%number_of_ranks = number_of_ranks
      adapter_instance%communicator = communicator
      adapter_instance%cell_center_mesh_2d_name = cell_center_mesh_2d_name
      if (settings%write_3d_flow) then
         if (allocated(cell_center_mesh_3d_name)) then
            adapter_instance%cell_center_mesh_3d_name = cell_center_mesh_3d_name
         end if
         adapter_instance%mesh_3d_size = mesh_3d_size
         if (allocated(cell_center_mesh_coordinates_3d)) then
            adapter_instance%cell_center_mesh_coordinates_3d = cell_center_mesh_coordinates_3d
         end if
      end if
      if (settings%read_sources_sinks .and. allocated(sources_sinks_mesh_name)) then
         adapter_instance%sources_sinks_mesh_name = sources_sinks_mesh_name
      end if

      adapter_instance%mesh_2d_size = mesh_2d_size
      adapter_instance%cell_center_mesh_coordinates_2d = cell_center_mesh_coordinates_2d

      adapter_instance%settings = settings
      call precice_adapter_select_quantities(adapter_instance)
   end function precice_adapter_constructor

   !===========================================================================
   !> Activate quantities from the independent exchange capabilities.
   subroutine precice_adapter_select_quantities(self)
      class(precice_adapter_t), intent(inout) :: self

      integer :: constituent_index

      self%quantities%bl%is_active = self%settings%write_2d_flow .or. self%settings%write_wave_2d_flow
      self%quantities%s1%is_active = self%settings%write_2d_flow .or. self%settings%write_wave_2d_flow
      self%quantities%flow_velocity_2d%is_active = self%settings%write_wave_2d_flow
      self%quantities%depth_averaged_flow_velocity_2d%is_active = self%settings%write_wave_2d_flow
      self%quantities%wind_velocity_2d%is_active = self%settings%write_wave_2d_flow
      self%quantities%vegetation_density%is_active = self%settings%write_wave_2d_flow
      self%quantities%vegetation_diameter%is_active = self%settings%write_wave_2d_flow
      self%quantities%vegetation_height%is_active = self%settings%write_wave_2d_flow
      self%quantities%rho%is_active = self%settings%write_3d_flow
      self%quantities%flow_velocity_3d%is_active = self%settings%write_3d_flow
      do constituent_index = 1, NUM_COUPLED_CONSTITUENTS
         self%quantities%constituent_writes(constituent_index)%is_active = self%settings%write_3d_flow
         self%quantities%constituent_reads(constituent_index)%is_active = self%settings%read_sources_sinks
      end do
      self%quantities%sinks_x%is_active = self%settings%read_sources_sinks
      self%quantities%sinks_y%is_active = self%settings%read_sources_sinks
      self%quantities%sinks_z_min%is_active = self%settings%read_sources_sinks
      self%quantities%sinks_z_max%is_active = self%settings%read_sources_sinks
      self%quantities%sources_x%is_active = self%settings%read_sources_sinks
      self%quantities%sources_y%is_active = self%settings%read_sources_sinks
      self%quantities%sources_z_min%is_active = self%settings%read_sources_sinks
      self%quantities%sources_z_max%is_active = self%settings%read_sources_sinks
      self%quantities%sources_sinks_discharge%is_active = self%settings%read_sources_sinks
      self%quantities%sources_velocity_magnitude%is_active = self%settings%read_sources_sinks
      self%quantities%sources_velocity_direction%is_active = self%settings%read_sources_sinks
   end subroutine precice_adapter_select_quantities

   !===========================================================================
   !> Initialize the preCICE adapter and preCICE participant.
   !! Creates the preCICE participant (with or without communicator), registers mesh vertices,
   !! produces initial data if required, and calls preCICE initialize.
   subroutine precice_adapter_initialize(self, success)
      use precice, only: precicef_set_vertices, precicef_initialize, &
                         precicef_create_with_communicator, precicef_create, &
                         precicef_requires_initial_data, precicef_get_mesh_dimensions, &
                         precicef_set_mesh_access_region
      use MessageHandling, only: mess, LEVEL_ERROR
      use m_unstruc_model_data, only: md_restartfile
      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self
      logical, intent(out) :: success !< Whether adapter initialization completed successfully.

      integer(kind=c_int) :: is_initial_data_required = 0_c_int
      integer(kind=c_int) :: sources_sinks_mesh_dims = 0_c_int

      success = .false.
      if (len_trim(md_restartfile) > 0) then
         call mess(LEVEL_ERROR, 'Restarting with the preCICE adapter is not yet implemented.')
         return
      end if
      if (self%settings%write_3d_flow) then
         if (.not. allocated(self%cell_center_mesh_3d_name) .or. .not. allocated(self%cell_center_mesh_coordinates_3d)) then
            call mess(LEVEL_ERROR, 'Writing 3D flow fields requires the 3D cell-center mesh.')
            return
         end if
      end if
      if (self%settings%read_sources_sinks) then
         if (.not. allocated(self%sources_sinks_mesh_name)) then
            call mess(LEVEL_ERROR, 'Reading source/sink forcing requires the name of the sources/sinks mesh.')
            return
         end if
      end if

      if (self%is_communicator_set) then
         call precicef_create_with_communicator(self%name, self%config_file, self%my_rank, &
                                                self%number_of_ranks, self%communicator, len(self%name), &
                                                len(self%config_file))
      else
         call precicef_create(self%name, self%config_file, self%my_rank, self%number_of_ranks, &
                              len(self%name), len(self%config_file))
      end if
      self%participant_created = .true.

      allocate (self%vertex_ids_2d(self%mesh_2d_size))
      call precicef_set_vertices(self%cell_center_mesh_2d_name, self%mesh_2d_size, self%cell_center_mesh_coordinates_2d, self%vertex_ids_2d, len(self%cell_center_mesh_2d_name))

      if (self%settings%write_3d_flow) then
         allocate (self%vertex_ids_3d(self%mesh_3d_size))
         call precicef_set_vertices(self%cell_center_mesh_3d_name, self%mesh_3d_size, self%cell_center_mesh_coordinates_3d, self%vertex_ids_3d, len(self%cell_center_mesh_3d_name))
      end if
      if (self%settings%read_sources_sinks) then
         call precicef_get_mesh_dimensions(self%sources_sinks_mesh_name, sources_sinks_mesh_dims, len(self%sources_sinks_mesh_name))
         if (sources_sinks_mesh_dims /= 2) then
            call mess(LEVEL_ERROR, 'preCICE mesh "'//trim(self%sources_sinks_mesh_name)//'" does not have 2 dimensions.')
            call precice_adapter_finalize(self)
            deallocate (self%vertex_ids_2d)
            if (allocated(self%vertex_ids_3d)) then
               deallocate (self%vertex_ids_3d)
            end if
            return
         end if
         self%sources_sinks_bounding_box = [-1.0_c_double, 1.0_c_double, -1.0_c_double, 1.0_c_double] ! All coupled_sources_sinks have coordinates 0.0,0.0
         call precicef_set_mesh_access_region(self%sources_sinks_mesh_name, self%sources_sinks_bounding_box, len(self%sources_sinks_mesh_name))
      end if

      call precicef_requires_initial_data(is_initial_data_required)
      if (is_initial_data_required /= 0) then
         if (.not. (self%settings%write_2d_flow .or. self%settings%write_wave_2d_flow .or. &
                    self%settings%write_3d_flow)) then
            call mess(LEVEL_ERROR, 'Initial preCICE field data requires at least one enabled field-writing capability.')
            call precice_adapter_finalize(self)
            deallocate (self%vertex_ids_2d)
            return
         end if
         call precice_adapter_write_data(self)
      end if

      call precicef_initialize()
      ! In case FM needs to read initial data (Initialize=true in precice config file),
      ! we are required do  read call here.
      ! If there is no initial data from the other participant, everything will be 0 (mesh and quantities)
      call precice_adapter_read(self)
      self%summed_time_progress = 0.0_dp
      success = .true.
   end subroutine precice_adapter_initialize

   !===========================================================================
   !> Add the model time step to the time of the current preCICE time window and check whether its end is reached.
   !! At the end of the time window (synchronization moment) data must be exchanged.
   subroutine precice_adapter_check_sync_moment(self, timestep, is_sync_moment)
      use precice, only: precicef_get_max_time_step_size, precicef_is_coupling_ongoing
      use precision, only: dp
      use MessageHandling, only: mess, LEVEL_ERROR

      implicit none(type, external)

      class(precice_adapter_t), intent(inout) :: self
      real(kind=dp), intent(in) :: timestep !< Model time step [s].
      logical, intent(out) :: is_sync_moment !< True if the end of the preCICE time window is reached.

      real(kind=dp), parameter :: min_user_timestep = 1.0_dp !< Minimum allowed user timestep
      real(kind=dp), parameter :: eps = 1.0e-5_dp !< Tolerance for comparing summed_time_progress with max_timestep
      integer(kind=c_int) :: is_ongoing
      real(kind=c_double) :: max_timestep

      is_sync_moment = .false.

      call precicef_is_coupling_ongoing(is_ongoing)
      if (is_ongoing == 0) then
         return ! Skip if the connection is no longer ongoing.
      end if

      call precicef_get_max_time_step_size(max_timestep)
      self%summed_time_progress = self%summed_time_progress + timestep
      if (self%summed_time_progress > max_timestep + min_user_timestep) then
         call mess(LEVEL_ERROR, "Summed user time steps are beyond the preCICE coupling window!")
         return
      end if
      is_sync_moment = self%summed_time_progress > max_timestep - eps
   end subroutine precice_adapter_check_sync_moment

   !===========================================================================
   !> Write the model data to preCICE and advance preCICE by one time window.
   !! Called at the end of a time window (synchronization moment, see the facade):
   !! - Remesh the 3D mesh when writing 3D fields
   !! - Write the active quantities
   !! - Advance preCICE
   subroutine precice_adapter_write(self)
      use precice, only: precicef_get_max_time_step_size, precicef_advance, &
                         precicef_is_time_window_complete, precicef_reset_mesh, precicef_set_vertices
      use fm_precice_adapter_utils, only: set_cell_center_mesh_zcoords
      use m_flow, only: kmx, zws

      implicit none(type, external)

      class(precice_adapter_t), intent(inout) :: self

      integer(kind=c_int) :: is_time_window_complete
      real(kind=c_double) :: max_timestep

      call precicef_get_max_time_step_size(max_timestep)
      ! Remesh the 3D mesh; that only works if the time window is complete (i.e. preCICE is ready for a new mesh).
      if (self%settings%write_3d_flow) then
         call precicef_is_time_window_complete(is_time_window_complete)
         if (is_time_window_complete == 1) then
            call precicef_reset_mesh(self%cell_center_mesh_3d_name, len(self%cell_center_mesh_3d_name))
            call set_cell_center_mesh_zcoords(self%mesh_2d_size, kmx, zws, self%cell_center_mesh_coordinates_3d)
            call precicef_set_vertices(self%cell_center_mesh_3d_name, self%mesh_3d_size, self%cell_center_mesh_coordinates_3d, self%vertex_ids_3d, len(self%cell_center_mesh_3d_name))
         end if
      end if
      call precice_adapter_write_data(self)
      call precicef_advance(max_timestep)
      self%summed_time_progress = 0.0_dp ! The next time window starts
   end subroutine precice_adapter_write

   !===========================================================================
   !> Read the data of the other participants from preCICE and install it in the FM administration.
   !! Called at the start of a time window (synchronization moment, see the facade):
   !! - Read source/sink forcing at relative time zero when enabled
   !! - Install the sources/sinks in the FM administration
   !! Also used after preCICE initialization to read initial data. No-op when reading is disabled.
   subroutine precice_adapter_read(self)
      use precision, only: dp

      implicit none(type, external)

      class(precice_adapter_t), intent(inout) :: self

      if (self%settings%read_sources_sinks) then
         call precice_adapter_read_source_sink_data(self, 0.0_dp)
         call precice_adapter_add_to_fm_administration(self)
      end if
   end subroutine precice_adapter_read

   !===========================================================================
   !> Finalize the preCICE adapter and perform preCICE shutdown.
   subroutine precice_adapter_finalize(self)
      use precice, only: precicef_finalize
      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self

      call precice_adapter_deallocate_read_arrays(self)
      if (self%participant_created) then
         call precicef_finalize()
         self%participant_created = .false.
      end if
   end subroutine precice_adapter_finalize

   !===========================================================================
   !> Deallocate the arrays used for reading the sources/sinks data from preCICE.
   subroutine precice_adapter_deallocate_read_arrays(self)
      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self

      if (allocated(self%sources_sinks_mesh_coordinates)) deallocate (self%sources_sinks_mesh_coordinates)
      if (allocated(self%vertex_ids_sources_sinks)) deallocate (self%vertex_ids_sources_sinks)
      if (allocated(self%sinks_x)) deallocate (self%sinks_x)
      if (allocated(self%sinks_y)) deallocate (self%sinks_y)
      if (allocated(self%sinks_z_min)) deallocate (self%sinks_z_min)
      if (allocated(self%sinks_z_max)) deallocate (self%sinks_z_max)
      if (allocated(self%sources_x)) deallocate (self%sources_x)
      if (allocated(self%sources_y)) deallocate (self%sources_y)
      if (allocated(self%sources_z_min)) deallocate (self%sources_z_min)
      if (allocated(self%sources_z_max)) deallocate (self%sources_z_max)
      if (allocated(self%sources_sinks_discharge)) deallocate (self%sources_sinks_discharge)
      if (allocated(self%sources_velocity_magnitude)) deallocate (self%sources_velocity_magnitude)
      if (allocated(self%sources_velocity_direction)) deallocate (self%sources_velocity_direction)
      if (allocated(self%sources_sinks_constituents)) deallocate (self%sources_sinks_constituents)
   end subroutine precice_adapter_deallocate_read_arrays

   !===========================================================================
   !> Allocate or reallocate the arrays for reading the sources/sinks data from preCICE.
   subroutine precice_adapter_allocate_read_arrays(self, dimension_in)
      use m_alloc, only: realloc

      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self
      integer, intent(in) :: dimension_in

      self%mesh_sources_sinks_size = dimension_in

      call realloc(self%sources_sinks_mesh_coordinates, 2 * self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%vertex_ids_sources_sinks, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sinks_x, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sinks_y, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sinks_z_min, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sinks_z_max, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sources_x, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sources_y, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sources_z_min, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sources_z_max, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sources_sinks_discharge, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sources_velocity_magnitude, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sources_velocity_direction, self%mesh_sources_sinks_size, keepExisting=.false.)
      call realloc(self%sources_sinks_constituents, [NUM_COUPLED_CONSTITUENTS, self%mesh_sources_sinks_size], keepExisting=.false.)
   end subroutine precice_adapter_allocate_read_arrays

   !===========================================================================
   !> Write the currently active model quantities to the registered preCICE meshes.
   !! Quantities published:
   !! - `s1` (sea_surface_height) written to 2D mesh when active.
   !! - `bl` (sea_floor_depth_below_geoid) written to 2D mesh when active (note the sign inversion).
   !! - `rho` (sea_water_potential_density) written to 3D mesh when active.
   !! - `flow_velocity_2d` (top-layer ucx/ucy per 2D cell) written to 2D mesh when active.
   !! - `depth_averaged_flow_velocity_2d` (ucxq/ucyq per 2D cell) written to 2D mesh when active.
   !! All 3D fields are packed using the mesh's active cell/layer indices.
   subroutine precice_adapter_write_data(self)
      use precice, only: precicef_write_data
      use precision, only: dp
      use MessageHandling, only: mess, LEVEL_ERROR
      use m_flow, only: s1, ucx, ucy, ucz, ucxq, ucyq, kmx
      use m_flowgeom, only: bl, ndx2d, ndx
      use m_links_to_centers, only: links_to_centers
      use m_turbulence, only: potential_density
      use m_transport, only: numconst, constituents
      use m_vegetation, only: stemdens, stemdiam, stemheight
      use m_wind, only: wx, wy, jawind
      use fm_precice_adapter_utils, only: pack_cell_center_mesh_data, pack_top_layer_mesh_data

      implicit none(type, external)
      class(precice_adapter_t), intent(in) :: self

      integer :: constituent_index
      real(kind=c_double), dimension(:), allocatable :: flow_velocity_3d_buffer
      real(kind=c_double), dimension(:), allocatable :: velocity_2d_buffer
      real(kind=c_double), dimension(:), allocatable :: depth_avg_velocity_2d_buffer
      real(kind=c_double), dimension(:), allocatable :: wind_2d_buffer
      real(kind=c_double), dimension(:), allocatable :: scalar_3d_buffer
      real(kind=dp), dimension(:), allocatable :: wind_x_cell, wind_y_cell

      if (self%quantities%s1%is_active) then
         call precicef_write_data(self%cell_center_mesh_2d_name, self%quantities%s1%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  s1, len(self%cell_center_mesh_2d_name), len_trim(self%quantities%s1%standard_name))
      end if
      if (self%quantities%bl%is_active) then
         call precicef_write_data(self%cell_center_mesh_2d_name, self%quantities%bl%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  -1 * bl(1:ndx2d), len(self%cell_center_mesh_2d_name), len_trim(self%quantities%bl%standard_name))
      end if
      if (self%quantities%flow_velocity_2d%is_active) then
         ! Top-layer (ucx, ucy) per 2D cell, interleaved as (x1,y1,x2,y2,...). For kmx == 0 the top layer is the 2D cell itself.
         allocate (velocity_2d_buffer(self%mesh_2d_size * 2))
         call pack_top_layer_mesh_data(self%mesh_2d_size, ucx, velocity_2d_buffer(1 :: 2))
         call pack_top_layer_mesh_data(self%mesh_2d_size, ucy, velocity_2d_buffer(2 :: 2))
         call precicef_write_data(self%cell_center_mesh_2d_name, self%quantities%flow_velocity_2d%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  velocity_2d_buffer, len(self%cell_center_mesh_2d_name), &
                                  len_trim(self%quantities%flow_velocity_2d%standard_name))
      end if
      if (self%quantities%depth_averaged_flow_velocity_2d%is_active) then
         ! Depth-averaged (ucxq, ucyq) per 2D cell, interleaved as (x1,y1,x2,y2,...).
         allocate (depth_avg_velocity_2d_buffer(self%mesh_2d_size * 2))
         depth_avg_velocity_2d_buffer(1 :: 2) = ucxq(1:self%mesh_2d_size)
         depth_avg_velocity_2d_buffer(2 :: 2) = ucyq(1:self%mesh_2d_size)
         call precicef_write_data(self%cell_center_mesh_2d_name, self%quantities%depth_averaged_flow_velocity_2d%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  depth_avg_velocity_2d_buffer, len(self%cell_center_mesh_2d_name), &
                                  len_trim(self%quantities%depth_averaged_flow_velocity_2d%standard_name))
      end if
      if (self%quantities%wind_velocity_2d%is_active .and. jawind > 0) then
         ! wx/wy live on edges (lnx); average them to cell centres with the link weights.
         ! links_to_centers assumes the 2D link layout (lnkx == lnx), so only 2D models are supported.
         if (kmx > 0) then
            call mess(LEVEL_ERROR, "wind_velocity is only supported for 2D models (kmx == 0)")
            return
         end if
         allocate (wind_x_cell(ndx), wind_y_cell(ndx))
         call links_to_centers(wind_x_cell, wx)
         call links_to_centers(wind_y_cell, wy)
         allocate (wind_2d_buffer(self%mesh_2d_size * 2))
         wind_2d_buffer(1 :: 2) = wind_x_cell(1:self%mesh_2d_size)
         wind_2d_buffer(2 :: 2) = wind_y_cell(1:self%mesh_2d_size)
         call precicef_write_data(self%cell_center_mesh_2d_name, self%quantities%wind_velocity_2d%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  wind_2d_buffer, len(self%cell_center_mesh_2d_name), &
                                  len_trim(self%quantities%wind_velocity_2d%standard_name))
      end if
      if (allocated(stemdens)) then
         if (self%quantities%vegetation_density%is_active) then
            call precicef_write_data(self%cell_center_mesh_2d_name, self%quantities%vegetation_density%standard_name, &
                                     size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                     stemdens(1:self%mesh_2d_size), len(self%cell_center_mesh_2d_name), &
                                     len_trim(self%quantities%vegetation_density%standard_name))
         end if
      endif
      if (allocated(stemdiam)) then
         if (self%quantities%vegetation_diameter%is_active) then
            call precicef_write_data(self%cell_center_mesh_2d_name, self%quantities%vegetation_diameter%standard_name, &
                                     size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                     stemdiam(1:self%mesh_2d_size), len(self%cell_center_mesh_2d_name), &
                                     len_trim(self%quantities%vegetation_diameter%standard_name))
         end if
      endif
      if (allocated(stemheight)) then
         if (self%quantities%vegetation_height%is_active) then
            call precicef_write_data(self%cell_center_mesh_2d_name, self%quantities%vegetation_height%standard_name, &
                                     size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                     stemheight(1:self%mesh_2d_size), len(self%cell_center_mesh_2d_name), &
                                     len_trim(self%quantities%vegetation_height%standard_name))
         end if
      end if
      if (self%mesh_3d_size < 1) then
         return ! 2D model: there are no 3D data to write.
      end if
      if (self%quantities%rho%is_active) then
         allocate (scalar_3d_buffer(self%mesh_3d_size))
         call pack_cell_center_mesh_data(self%mesh_2d_size, kmx, potential_density, scalar_3d_buffer)
         call precicef_write_data(self%cell_center_mesh_3d_name, self%quantities%rho%standard_name, &
                                  size(self%vertex_ids_3d), self%vertex_ids_3d, &
                                  scalar_3d_buffer, len(self%cell_center_mesh_3d_name), len_trim(self%quantities%rho%standard_name))
      end if
      if (self%quantities%flow_velocity_3d%is_active) then
         allocate (flow_velocity_3d_buffer(self%mesh_3d_size * 3))
         call pack_cell_center_mesh_data(self%mesh_2d_size, kmx, ucx, flow_velocity_3d_buffer(1 :: 3))
         call pack_cell_center_mesh_data(self%mesh_2d_size, kmx, ucy, flow_velocity_3d_buffer(2 :: 3))
         call pack_cell_center_mesh_data(self%mesh_2d_size, kmx, ucz, flow_velocity_3d_buffer(3 :: 3))
         call precicef_write_data(self%cell_center_mesh_3d_name, self%quantities%flow_velocity_3d%standard_name, &
                                  size(self%vertex_ids_3d), self%vertex_ids_3d, &
                                  flow_velocity_3d_buffer, len(self%cell_center_mesh_3d_name), len_trim(self%quantities%flow_velocity_3d%standard_name))
      end if
      ! Write constituents. At the moment we support only up to NUM_COUPLED_CONSTITUENTS (=10).
      if (.not. any(self%quantities%constituent_writes%is_active)) then
         return
      end if
      if (numconst > NUM_COUPLED_CONSTITUENTS) then
         call mess(LEVEL_ERROR, "The number of configured D-Flow FM constituents exceeds maximum! (10)")
      end if
      if (numconst > 0 .and. .not. allocated(scalar_3d_buffer)) then
         allocate (scalar_3d_buffer(self%mesh_3d_size))
      end if
      do constituent_index = 1, min(NUM_COUPLED_CONSTITUENTS, numconst)
         if (.not. self%quantities%constituent_writes(constituent_index)%is_active) then
            cycle
         end if
         call pack_cell_center_mesh_data(self%mesh_2d_size, kmx, constituents(constituent_index, :), scalar_3d_buffer)
         call precicef_write_data(self%cell_center_mesh_3d_name, &
                                  self%quantities%constituent_writes(constituent_index)%standard_name, &
                                  size(self%vertex_ids_3d), self%vertex_ids_3d, &
                                  scalar_3d_buffer, len(self%cell_center_mesh_3d_name), &
                                  len_trim(self%quantities%constituent_writes(constituent_index)%standard_name))
      end do
   end subroutine precice_adapter_write_data

   !===========================================================================
   !> Read the quantities from preCICE for the coupled sources and sinks
   !! Store them in the adapter instance for later use in the FM administration
   !! Quantities read:
   !! - `vertex_ids_2d`                                         created by preCICE, added to source_sinks%name
   !! - `mesh_coordinates`                                   not needed, they are all zero
   !! - `sinks_x, sinks_y, sinks_z_min, sinks_z_max`         might be zero if this is a source-only coupling
   !! - `sources_x, sources_y, sources_z_min, sources_z_max` might be zero if this is a sink-only coupling
   !! - `discharge`
   !! Each quantity is read only if it is active.
   subroutine precice_adapter_read_source_sink_data(self, current_time_in_window)
      use precice, only: precicef_get_mesh_vertex_size, &
                         precicef_get_mesh_vertex_ids_and_coordinates
      use precision, only: dp
      use MessageHandling, only: mess, LEVEL_ERROR
      use m_transport, only: numconst
      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self
      real(kind=dp), intent(in) :: current_time_in_window
      integer :: mesh_sources_sinks_size

      integer :: constituent_index

      call precicef_get_mesh_vertex_size(self%sources_sinks_mesh_name, mesh_sources_sinks_size, len(self%sources_sinks_mesh_name))
      call precice_adapter_allocate_read_arrays(self, mesh_sources_sinks_size)
      call precicef_get_mesh_vertex_ids_and_coordinates(self%sources_sinks_mesh_name, &
                                                        self%mesh_sources_sinks_size, &
                                                        self%vertex_ids_sources_sinks, &
                                                        self%sources_sinks_mesh_coordinates, &
                                                        len(self%sources_sinks_mesh_name))
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sinks_x, current_time_in_window, self%sinks_x)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sinks_y, current_time_in_window, self%sinks_y)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sinks_z_min, current_time_in_window, self%sinks_z_min)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sinks_z_max, current_time_in_window, self%sinks_z_max)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sources_x, current_time_in_window, self%sources_x)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sources_y, current_time_in_window, self%sources_y)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sources_z_min, current_time_in_window, self%sources_z_min)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sources_z_max, current_time_in_window, self%sources_z_max)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sources_sinks_discharge, current_time_in_window, &
                                         self%sources_sinks_discharge)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sources_velocity_magnitude, current_time_in_window, &
                                         self%sources_velocity_magnitude)
      call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                         self%quantities%sources_velocity_direction, current_time_in_window, &
                                         self%sources_velocity_direction)
      do constituent_index = 1, min(NUM_COUPLED_CONSTITUENTS, numconst)
         call precice_adapter_read_quantity(self%sources_sinks_mesh_name, self%vertex_ids_sources_sinks, &
                                            self%quantities%constituent_reads(constituent_index), &
                                            current_time_in_window, &
                                            self%sources_sinks_constituents(constituent_index, :))
      end do
   end subroutine precice_adapter_read_source_sink_data

   !===========================================================================
   !> Read one received quantity from preCICE into `values`, but only if the quantity is active.
   !! An inactive quantity is not requested from preCICE and `values` is left unchanged.
   subroutine precice_adapter_read_quantity(mesh_name, vertex_ids, quantity, current_time_in_window, values)
      use precice, only: precicef_read_data
      use precision, only: dp

      implicit none(type, external)
      character(kind=c_char, len=*), intent(in) :: mesh_name !< Mesh to read from.
      integer(kind=c_int), dimension(:), intent(in) :: vertex_ids !< Vertex ids of the mesh, as assigned by preCICE.
      type(quantity_t), intent(in) :: quantity !< Quantity to read, when active.
      real(kind=dp), intent(in) :: current_time_in_window !< Relative time in the preCICE time window.
      real(kind=c_double), dimension(:), intent(inout) :: values !< Receives one value per vertex.

      if (.not. quantity%is_active) then
         return
      end if
      call precicef_read_data(mesh_name, quantity%standard_name, size(vertex_ids), vertex_ids, &
                              current_time_in_window, values, len(mesh_name), len_trim(quantity%standard_name))
   end subroutine precice_adapter_read_quantity

   !===========================================================================
   !> Read the wave quantities from preCICE on the 2D cell-center mesh and
    !! store them in the m_waves arrays used by the FM wave forcing.
   subroutine precice_adapter_read_wave_data(self, current_time_in_window)
      use precice, only: precicef_read_data
      use precision, only: dp
      use m_waves, only: hwavcom, twavcom, phiwav, sxwav, sywav, uorbwav, sbxwav, sbywav, mxwav, mywav, dsurf, dwcap

      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self
      real(kind=dp), intent(in) :: current_time_in_window

      real(kind=c_double), dimension(:), allocatable :: wave_buffer
      real(kind=c_double), dimension(:), allocatable :: wave_vector_buffer
      integer :: i
      real(kind=c_double) :: wave_height_vector_x, wave_height_vector_y

      allocate (wave_buffer(self%mesh_2d_size))
      allocate (wave_vector_buffer(self%mesh_2d_size * 2))

      ! get combined vector quantity wave_significant_height_vector_from_direction -> hwavcom, phiwav
      if (self%quantities%wave_significant_height_vector_from_direction%is_active) then
         call precicef_read_data(self%cell_center_mesh_2d_name, self%quantities%wave_significant_height_vector_from_direction%standard_name, &
                                 size(self%vertex_ids_2d), self%vertex_ids_2d, current_time_in_window, wave_vector_buffer, &
                                 len(self%cell_center_mesh_2d_name), len_trim(self%quantities%wave_significant_height_vector_from_direction%standard_name))
         do i = 1, self%mesh_2d_size
            wave_height_vector_x = wave_vector_buffer(2 * i - 1)
            wave_height_vector_y = wave_vector_buffer(2 * i)
            hwavcom(i) = sqrt(wave_height_vector_x**2 + wave_height_vector_y**2)
            phiwav(i) = atan2(wave_height_vector_y, wave_height_vector_x)
         end do
      end if

      ! same pattern for wave_estimated_peak_period -> twavcom,
      if (self%quantities%wave_estimated_peak_period%is_active) then
         call precicef_read_data(self%cell_center_mesh_2d_name, self%quantities%wave_estimated_peak_period%standard_name, &
                                 size(self%vertex_ids_2d), self%vertex_ids_2d, current_time_in_window, wave_buffer, &
                                 len(self%cell_center_mesh_2d_name), len_trim(self%quantities%wave_estimated_peak_period%standard_name))
         twavcom(1:self%mesh_2d_size) = wave_buffer
      end if
      ! same pattern wave_orbital_velocity -> uorbwav
      if (self%quantities%wave_orbital_velocity%is_active) then
         call precicef_read_data(self%cell_center_mesh_2d_name, self%quantities%wave_orbital_velocity%standard_name, &
                                 size(self%vertex_ids_2d), self%vertex_ids_2d, current_time_in_window, wave_buffer, &
                                 len(self%cell_center_mesh_2d_name), len_trim(self%quantities%wave_orbital_velocity%standard_name))
         uorbwav(1:self%mesh_2d_size) = wave_buffer
      end if
      ! same pattern wave_dissipation_surface_breaking -> dsurf
      if (self%quantities%wave_dissipation_surface_breaking%is_active) then
         call precicef_read_data(self%cell_center_mesh_2d_name, self%quantities%wave_dissipation_surface_breaking%standard_name, &
                                 size(self%vertex_ids_2d), self%vertex_ids_2d, current_time_in_window, wave_buffer, &
                                 len(self%cell_center_mesh_2d_name), len_trim(self%quantities%wave_dissipation_surface_breaking%standard_name))
         dsurf(1:self%mesh_2d_size) = wave_buffer
      end if
      ! same pattern wave_dissipation_whitecapping -> dwcap
      if (self%quantities%wave_dissipation_whitecapping%is_active) then
         call precicef_read_data(self%cell_center_mesh_2d_name, self%quantities%wave_dissipation_whitecapping%standard_name, &
                                 size(self%vertex_ids_2d), self%vertex_ids_2d, current_time_in_window, wave_buffer, &
                                 len(self%cell_center_mesh_2d_name), len_trim(self%quantities%wave_dissipation_whitecapping%standard_name))
         dwcap(1:self%mesh_2d_size) = wave_buffer
      end if

      ! vector quantities
      ! wave_force = (eastward_wave_force -> sxwav, northward_wave_force -> sywav)
      if (self%quantities%wave_force%is_active) then
         call precicef_read_data(self%cell_center_mesh_2d_name, self%quantities%wave_force%standard_name, &
                                 size(self%vertex_ids_2d), self%vertex_ids_2d, current_time_in_window, wave_vector_buffer, &
                                 len(self%cell_center_mesh_2d_name), len_trim(self%quantities%wave_force%standard_name))
         sxwav(1:self%mesh_2d_size) = wave_vector_buffer(1 :: 2)
         sywav(1:self%mesh_2d_size) = wave_vector_buffer(2 :: 2)
      end if
      ! wave_forcing_term_in_water_body -> (mxwav, mywav) (same pattern as wave_force)
      if (self%quantities%wave_forcing_term_in_water_body%is_active) then
         call precicef_read_data(self%cell_center_mesh_2d_name, self%quantities%wave_forcing_term_in_water_body%standard_name, &
                                 size(self%vertex_ids_2d), self%vertex_ids_2d, current_time_in_window, wave_vector_buffer, &
                                 len(self%cell_center_mesh_2d_name), len_trim(self%quantities%wave_forcing_term_in_water_body%standard_name))
         sbxwav(1:self%mesh_2d_size) = wave_vector_buffer(1 :: 2)
         sbywav(1:self%mesh_2d_size) = wave_vector_buffer(2 :: 2)
      end if
      ! same pattern for wave_mass_flux -> mxwav, mywav
      if (self%quantities%wave_mass_flux%is_active) then
         call precicef_read_data(self%cell_center_mesh_2d_name, self%quantities%wave_mass_flux%standard_name, &
                                 size(self%vertex_ids_2d), self%vertex_ids_2d, current_time_in_window, wave_vector_buffer, &
                                 len(self%cell_center_mesh_2d_name), len_trim(self%quantities%wave_mass_flux%standard_name))
         mxwav(1:self%mesh_2d_size) = wave_vector_buffer(1 :: 2)
         mywav(1:self%mesh_2d_size) = wave_vector_buffer(2 :: 2)
      end if
   end subroutine precice_adapter_read_wave_data

   !===========================================================================
   !> Add the coupled sources and sinks read from preCICE to the FM administration
   !! Compare with the 3 nearfield::*ToSrc functions for the coupling via DIMR
   !! Assumption: a coupled_source_sink from preCICE is not completely empty
   !! No checks needed: invalid data will be zero and need to be zero in the FM administration
   !! TODO: When computing in parallel, checks might be needed for sources/sinks outside the local domain
   !! TODO, optionally: lump sources/sinks in the same cell
   !! TODO, optionally: dealloc self%sink/self%source arrays after use
   subroutine precice_adapter_add_to_fm_administration(self)
      use m_cellmask_from_polygon_set, only: t_netcell_set
      use m_transport, only: numconst

      class(precice_adapter_t), intent(inout) :: self
      integer :: i
      integer :: sink_cell
      integer :: source_cell
      integer :: constituent_index
      type(t_netcell_set) :: netcell_cache

      netcell_cache = t_netcell_set()
      if (.not. allocated(source_sinks%name)) then
         call source_sinks%initialize(1)
      end if
      source_sinks%num_total = source_sinks%num_total - source_sinks%num_nearfield
      source_sinks%num_nearfield = 0

      call source_sinks%realloc(source_sinks%num_total + self%mesh_sources_sinks_size)
      do i = 1, self%mesh_sources_sinks_size
         sink_cell = netcell_cache%find_netcell(self%sinks_x(i), self%sinks_y(i))
         source_cell = netcell_cache%find_netcell(self%sources_x(i), self%sources_y(i))
         ! sink_cell=0 and source_cell=0:
         !    Both source and sink location are outside this domain
         !    Still this source_sink needs to be added to avoid hampering the MPI communication in D-Flow FM (see subroutine reduce_srsn)
         !    D-Flow FM will handle it correctly
         source_sinks%num_total = source_sinks%num_total + 1
         source_sinks%num_nearfield = source_sinks%num_nearfield + 1

         write (source_sinks%name(source_sinks%num_total), '(a,i0.4,a)') "preCICE_", self%vertex_ids_sources_sinks(i), c_null_char

         source_sinks%indices(source_sinks%num_total, FLOWCELL_SINK) = sink_cell
         source_sinks%z_bottom(source_sinks%num_total, SINK_SIDE) = self%sinks_z_min(i)
         source_sinks%z_top(source_sinks%num_total, SINK_SIDE) = self%sinks_z_max(i)

         source_sinks%indices(source_sinks%num_total, FLOWCELL_SOURCE) = source_cell
         source_sinks%z_bottom(source_sinks%num_total, SOURCE_SIDE) = self%sources_z_min(i)
         source_sinks%z_top(source_sinks%num_total, SOURCE_SIDE) = self%sources_z_max(i)

         source_sink_all_discharges(1, source_sinks%num_total) = abs(self%sources_sinks_discharge(i))
         if (comparereal(self%sources_velocity_magnitude(i), 0.0_dp) == 0) then
            source_sinks%discharge_cosine(source_sinks%num_total, SOURCE_SIDE) = 0.0_dp
            source_sinks%discharge_sine(source_sinks%num_total, SOURCE_SIDE) = 0.0_dp
            source_sinks%area(source_sinks%num_total) = 0.0_dp
         else
            source_sinks%discharge_cosine(source_sinks%num_total, SOURCE_SIDE) = cos(degrad * (90.0_dp - self%sources_velocity_direction(i)))
            source_sinks%discharge_sine(source_sinks%num_total, SOURCE_SIDE) = sin(degrad * (90.0_dp - self%sources_velocity_direction(i)))
            source_sinks%area(source_sinks%num_total) = abs(self%sources_sinks_discharge(i)) / self%sources_velocity_magnitude(i)
         end if
         do constituent_index = 1, min(NUM_COUPLED_CONSTITUENTS, numconst)
            source_sink_all_discharges(constituent_index + 1, source_sinks%num_total) = self%sources_sinks_constituents(constituent_index, i)
         end do
      end do

   end subroutine precice_adapter_add_to_fm_administration

end module fm_precice_adapter
