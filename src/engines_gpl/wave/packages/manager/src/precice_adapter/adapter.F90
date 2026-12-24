!> @file adapter.F90
!! @brief preCICE adapter implementation for D-Waves.
!!
!! This module implements a concrete adapter that extends the
!! `precice_adapter_interface_t` and provides routines to construct,
!! initialize, read, write (which also advances) and finalize a preCICE coupling instance.
!! It registers the first SWAN grid and writes wave quantities; reading flow data is not implemented yet.
module wave_precice_adapter
   use precice_adapter_interface, only: precice_adapter_interface_t
   use precice_adapter_capabilities, only: mesh_t, quantity_t, write_capabilities, DIRECTION_WRITE
   use precision, only: dp
   use, intrinsic :: iso_c_binding, only: c_int, c_char, c_double

   implicit none(type, external)

   private
   public :: precice_adapter_t
   public :: get_capabilities, export_capabilities, DEFAULT_PARTICIPANT_NAME, WAVE_MESH_2D

   !> Default participant name used by runtime construction and capability export.
   character(len=*), parameter :: DEFAULT_PARTICIPANT_NAME = 'dwaves'
   !> Declared mesh for the active points of the first SWAN grid.
   type(mesh_t), parameter :: WAVE_MESH_2D = mesh_t(name='dwaves_2d_nodes', dimensions=2)

   !> Container with all quantities used by the adapter.
   type :: quantities_t
      ! Writing
      type(quantity_t) :: height_from = quantity_t(standard_name="wave_significant_height_vector_from_direction", &
                                                 mesh_name=WAVE_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: period = quantity_t(standard_name="wave_estimated_peak_period", &
                                            mesh_name=WAVE_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: force = quantity_t(standard_name="wave_force", &
                                           mesh_name=WAVE_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: body_force = quantity_t(standard_name="wave_forcing_term_in_water_body", &
                                                mesh_name=WAVE_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: mass_flux = quantity_t(standard_name="wave_mass_flux", &
                                               mesh_name=WAVE_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: orbital_velocity = quantity_t(standard_name="wave_orbital_velocity", &
                                                      mesh_name=WAVE_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: diss_breaking = quantity_t(standard_name="wave_dissipation_surface_breaking", &
                                                   mesh_name=WAVE_MESH_2D%name, direction=DIRECTION_WRITE)
      type(quantity_t) :: diss_whitecapping = quantity_t(standard_name="wave_dissipation_whitecapping", &
                                                       mesh_name=WAVE_MESH_2D%name, direction=DIRECTION_WRITE)
   end type quantities_t

   !> Concrete preCICE adapter implementation.
   !! Extends `precice_adapter_interface_t`.
   type, extends(precice_adapter_interface_t) :: precice_adapter_t
      character(kind=c_char, len=:), allocatable :: config_file
      character(kind=c_char, len=:), allocatable :: name
      logical :: is_communicator_set = .false.
      logical :: participant_created = .false.
      integer(kind=c_int) :: communicator
      integer(kind=c_int) :: my_rank = 0_c_int
      integer(kind=c_int) :: number_of_ranks = 1_c_int
      character(kind=c_char, len=:), allocatable :: mesh_2d_name !< Name of the 2D mesh with the D-Waves grid points.
      real(kind=c_double), dimension(:), allocatable :: mesh_2d_coordinates !< Mesh coordinates: x1,y1,x2,y2,...,xN,yN
      integer(kind=c_int) :: mesh_2d_size = 0_c_int !< Number of vertices in the 2D mesh.
      integer(kind=c_int), dimension(:), allocatable :: vertex_ids_2d !< Vertex ids of the 2D mesh, assigned by preCICE.
      type(quantities_t) :: quantities
      real(kind=c_double), dimension(:), allocatable :: buffer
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

   !> Collect declared wave writes without loading a SWAN grid or starting preCICE.
   subroutine get_capabilities(meshes, quantities)
      type(mesh_t), dimension(:), allocatable, intent(out) :: meshes !< Declared meshes.
      type(quantity_t), dimension(:), allocatable, intent(out) :: quantities !< Declared mesh/direction exchanges.
      type(quantities_t) :: declarations

      meshes = [WAVE_MESH_2D]
      quantities = [declarations%height_from, declarations%period, declarations%force, declarations%body_force, &
                    declarations%mass_flux, declarations%orbital_velocity, declarations%diss_breaking, &
                    declarations%diss_whitecapping]
   end subroutine get_capabilities

   !> Export declarations without loading a model or starting preCICE.
   subroutine export_capabilities(filename, success)
      use, intrinsic :: iso_fortran_env, only: error_unit
      use dwaves_version_module, only: dwaves_version_id, getfullversionstring_dwaves
      character(len=*), intent(in) :: filename !< Output JSON path.
      logical, intent(out) :: success !< Whether the snapshot was written.
      type(mesh_t), dimension(:), allocatable :: meshes
      type(quantity_t), dimension(:), allocatable :: quantities
      character(len=len(dwaves_version_id)) :: version
      character(len=:), allocatable :: error_message

      call get_capabilities(meshes, quantities)
      call getfullversionstring_dwaves(version)
      call write_capabilities(filename, DEFAULT_PARTICIPANT_NAME, trim(version), meshes, quantities, success, error_message)
      if (.not. success) then
         write (error_unit, '(a)') 'Cannot export preCICE capabilities to "'//filename//'": '//error_message
      end if
   end subroutine export_capabilities

   !===========================================================================
   !> Constructor for `precice_adapter_t`.
   !! Allocates and populates a new adapter instance with the provided settings.
   !! @return pointer to newly allocated `precice_adapter_t` instance.
   function precice_adapter_constructor(config_file, name, is_communicator_set, communicator, my_rank, number_of_ranks, &
                                        mesh_2d_name, mesh_2d_size, mesh_2d_coordinates) result(adapter_instance)
      use, intrinsic :: iso_c_binding, only: c_int, c_char

      implicit none(type, external)

      character(kind=c_char, len=*), intent(in) :: config_file
      character(kind=c_char, len=*), intent(in) :: name
      logical, intent(in) :: is_communicator_set
      integer(kind=c_int), intent(in) :: communicator
      integer(kind=c_int), intent(in) :: my_rank
      integer(kind=c_int), intent(in) :: number_of_ranks
      character(kind=c_char, len=:), allocatable, intent(in) :: mesh_2d_name
      integer(kind=c_int), intent(in) :: mesh_2d_size
      real(kind=c_double), dimension(:), allocatable, intent(in) :: mesh_2d_coordinates
      type(precice_adapter_t), pointer :: adapter_instance

      allocate (adapter_instance)
      adapter_instance%config_file = config_file
      adapter_instance%name = name
      adapter_instance%is_communicator_set = is_communicator_set
      adapter_instance%my_rank = my_rank
      adapter_instance%number_of_ranks = number_of_ranks
      adapter_instance%communicator = communicator
      adapter_instance%quantities%height_from%is_active = .true.
      adapter_instance%quantities%period%is_active = .true.
      adapter_instance%quantities%force%is_active = .true.
      adapter_instance%quantities%body_force%is_active = .true.
      adapter_instance%quantities%mass_flux%is_active = .true.
      adapter_instance%quantities%orbital_velocity%is_active = .true.
      adapter_instance%quantities%diss_breaking%is_active = .true.
      adapter_instance%quantities%diss_whitecapping%is_active = .true.
      if (allocated(mesh_2d_name) .and. allocated(mesh_2d_coordinates)) then
         adapter_instance%mesh_2d_name = mesh_2d_name
         adapter_instance%mesh_2d_size = mesh_2d_size
         adapter_instance%mesh_2d_coordinates = mesh_2d_coordinates
      end if
   end function precice_adapter_constructor

   !===========================================================================
   !> Initialize the preCICE adapter and preCICE participant.
   !! Creates the preCICE participant (with or without communicator), registers the mesh vertices and calls preCICE initialize.
   subroutine precice_adapter_initialize(self, success)
      use precice, only: precicef_initialize, precicef_create_with_communicator, precicef_create, precicef_set_vertices
      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self
      logical, intent(out) :: success !< Whether adapter initialization completed successfully.

      if (self%is_communicator_set) then
         call precicef_create_with_communicator(self%name, self%config_file, self%my_rank, &
                                                self%number_of_ranks, self%communicator, len(self%name), &
                                                len(self%config_file))
      else
         call precicef_create(self%name, self%config_file, self%my_rank, self%number_of_ranks, &
                              len(self%name), len(self%config_file))
      end if
      self%participant_created = .true.

      if (allocated(self%mesh_2d_name)) then
         allocate (self%vertex_ids_2d(self%mesh_2d_size))
         call precicef_set_vertices(self%mesh_2d_name, self%mesh_2d_size, self%mesh_2d_coordinates, self%vertex_ids_2d, &
                                    len(self%mesh_2d_name))
      end if

      call precicef_initialize()
      success = .true.
   end subroutine precice_adapter_initialize

   !===========================================================================
   !> D-Waves computes a steady state solution per coupling window: every time step is a synchronization moment.
   subroutine precice_adapter_check_sync_moment(self, timestep, is_sync_moment)
      implicit none(type, external)

      class(precice_adapter_t), intent(inout) :: self
      real(kind=dp), intent(in) :: timestep !< D-Waves time step [s], not needed for a steady state solution.
      logical, intent(out) :: is_sync_moment !< Always true.

      if (loc(self) >= 0 .and. loc(timestep) >= 0) continue ! Suppress unused error.

      is_sync_moment = .true.
   end subroutine precice_adapter_check_sync_moment

   !===========================================================================
   !> Read the flow data of the new time window from preCICE.
   subroutine precice_adapter_read(self)
      implicit none(type, external)

      class(precice_adapter_t), intent(inout) :: self

      if (loc(self) >= 0) continue ! Suppress unused error.

      ! pseudo code: read the flow data from preCICE and store it in the D-Waves flow data (not implemented yet)
   end subroutine precice_adapter_read

   !===========================================================================
   !> Write the wave results of the completed time window to preCICE and advance preCICE by one time window.
   subroutine precice_adapter_write(self)
      use precice, only: precicef_get_max_time_step_size, precicef_advance

      implicit none(type, external)

      class(precice_adapter_t), intent(inout) :: self

      real(kind=c_double) :: max_timestep

      if (loc(self) >= 0) continue ! Suppress unused error.

      call precice_adapter_write_data(self)

      call precicef_get_max_time_step_size(max_timestep)
      call precicef_advance(max_timestep)
   end subroutine precice_adapter_write

   !===========================================================================
   !> Write the wave data.
   subroutine precice_adapter_write_data(self)
      use swan_flow_grid_maps
      use m_alloc, only: realloc
      use precice, only: precicef_write_data

      class(precice_adapter_t), intent(inout) :: self
      integer :: i, j, vertex

      ! Wave height and direction are combined in a vector, using dirc and dirs
      if (self%quantities%height_from%is_active) then
         call realloc(self%buffer, self%mesh_2d_size * 2, fill=0.0_dp, keepExisting=.false.)
         vertex = 0
         do j = 1, size(swan_output_fields%dirc, dim=2)
            do i = 1, size(swan_output_fields%dirc, dim=1)
               if (swan_grids(1)%kcs(i, j) == 0) cycle ! Skip points that are not part of the computational domain.
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%dirc(i, j), kind=c_double)
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%dirs(i, j), kind=c_double)
            end do
         end do
         call precicef_write_data(self%mesh_2d_name, self%quantities%height_from%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  self%buffer, len(self%mesh_2d_name), len_trim(self%quantities%height_from%standard_name))
      end if

      ! Wave period
      if (self%quantities%period%is_active) then
         call realloc(self%buffer, self%mesh_2d_size, fill=0.0_dp, keepExisting=.false.)
         vertex = 0
         do j = 1, size(swan_output_fields%period, dim=2)
            do i = 1, size(swan_output_fields%period, dim=1)
               if (swan_grids(1)%kcs(i, j) == 0) cycle ! Skip points that are not part of the computational domain.
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%period(i, j), kind=c_double)
            end do
         end do
         call precicef_write_data(self%mesh_2d_name, self%quantities%period%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  self%buffer, len(self%mesh_2d_name), len_trim(self%quantities%period%standard_name))
      end if

      ! Wave force vector
      if (self%quantities%force%is_active) then
         call realloc(self%buffer, self%mesh_2d_size * 2, fill=0.0_dp, keepExisting=.false.)
         vertex = 0
         do j = 1, size(swan_output_fields%fx, dim=2)
            do i = 1, size(swan_output_fields%fx, dim=1)
               if (swan_grids(1)%kcs(i, j) == 0) cycle ! Skip points that are not part of the computational domain.
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%fx(i, j), kind=c_double)
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%fy(i, j), kind=c_double)
            end do
         end do
         call precicef_write_data(self%mesh_2d_name, self%quantities%force%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  self%buffer, len(self%mesh_2d_name), len_trim(self%quantities%force%standard_name))
      end if

      ! Body force vector
      if (self%quantities%body_force%is_active) then
         call realloc(self%buffer, self%mesh_2d_size * 2, fill=0.0_dp, keepExisting=.false.)
         vertex = 0
         do j = 1, size(swan_output_fields%wsbodyu, dim=2)
            do i = 1, size(swan_output_fields%wsbodyu, dim=1)
               if (swan_grids(1)%kcs(i, j) == 0) cycle ! Skip points that are not part of the computational domain.
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%wsbodyu(i, j), kind=c_double)
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%wsbodyv(i, j), kind=c_double)
            end do
         end do
         call precicef_write_data(self%mesh_2d_name, self%quantities%body_force%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  self%buffer, len(self%mesh_2d_name), len_trim(self%quantities%body_force%standard_name))
      end if

      ! Mass flux vector
      if (self%quantities%mass_flux%is_active) then
         call realloc(self%buffer, self%mesh_2d_size * 2, fill=0.0_dp, keepExisting=.false.)
         vertex = 0
         do j = 1, size(swan_output_fields%mx, dim=2)
            do i = 1, size(swan_output_fields%mx, dim=1)
               if (swan_grids(1)%kcs(i, j) == 0) cycle ! Skip points that are not part of the computational domain.
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%mx(i, j), kind=c_double)
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%my(i, j), kind=c_double)
            end do
         end do
         call precicef_write_data(self%mesh_2d_name, self%quantities%mass_flux%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  self%buffer, len(self%mesh_2d_name), len_trim(self%quantities%mass_flux%standard_name))
      end if

      ! Orbital velocity
      if (self%quantities%orbital_velocity%is_active) then
         call realloc(self%buffer, self%mesh_2d_size, fill=0.0_dp, keepExisting=.false.)
         vertex = 0
         do j = 1, size(swan_output_fields%ubot, dim=2)
            do i = 1, size(swan_output_fields%ubot, dim=1)
               if (swan_grids(1)%kcs(i, j) == 0) cycle ! Skip points that are not part of the computational domain.
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%ubot(i, j), kind=c_double)
            end do
         end do
         call precicef_write_data(self%mesh_2d_name, self%quantities%orbital_velocity%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  self%buffer, len(self%mesh_2d_name), len_trim(self%quantities%orbital_velocity%standard_name))
      end if

      ! Dissipation due to surface breaking
      if (self%quantities%diss_breaking%is_active) then
         call realloc(self%buffer, self%mesh_2d_size, fill=0.0_dp, keepExisting=.false.)
         vertex = 0
         do j = 1, size(swan_output_fields%dissip, dim=2)
            do i = 1, size(swan_output_fields%dissip, dim=1)
               if (swan_grids(1)%kcs(i, j) == 0) cycle ! Skip points that are not part of the computational domain.
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%dissip(i, j, 2), kind=c_double)
            end do
         end do
         call precicef_write_data(self%mesh_2d_name, self%quantities%diss_breaking%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  self%buffer, len(self%mesh_2d_name), len_trim(self%quantities%diss_breaking%standard_name))
      end if

      ! Dissipation due to whitecapping
      if (self%quantities%diss_whitecapping%is_active) then
         call realloc(self%buffer, self%mesh_2d_size, fill=0.0_dp, keepExisting=.false.)
         vertex = 0
         do j = 1, size(swan_output_fields%dissip, dim=2)
            do i = 1, size(swan_output_fields%dissip, dim=1)
               if (swan_grids(1)%kcs(i, j) == 0) cycle ! Skip points that are not part of the computational domain.
               vertex = vertex + 1
               self%buffer(vertex) = real(swan_output_fields%dissip(i, j, 3), kind=c_double)
            end do
         end do
         call precicef_write_data(self%mesh_2d_name, self%quantities%diss_whitecapping%standard_name, &
                                  size(self%vertex_ids_2d), self%vertex_ids_2d, &
                                  self%buffer, len(self%mesh_2d_name), len_trim(self%quantities%diss_whitecapping%standard_name))
      end if
   end subroutine precice_adapter_write_data

   !===========================================================================
   !> Finalize the preCICE adapter and perform preCICE shutdown.
   subroutine precice_adapter_finalize(self)
      use precice, only: precicef_finalize
      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self

      if (self%participant_created) then
         call precicef_finalize()
         self%participant_created = .false.
      end if
   end subroutine precice_adapter_finalize

end module wave_precice_adapter
