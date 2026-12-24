!> @file adapter.F90
!! @brief preCICE adapter implementation for D-Waves.
!!
!! This module implements a concrete adapter that extends the
!! `precice_adapter_interface_t` and provides routines to construct,
!! initialize, read, write (which also advances) and finalize a preCICE coupling instance.
!! It is a stripped down copy of the D-Flow FM adapter: it only sets the mesh
!! and contains no reading or writing of model data yet.
module wave_precice_adapter
   use precice_adapter_interface, only: precice_adapter_interface_t
   use precice_adapter_capabilities, only: mesh_t, quantity_t, write_capabilities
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

   !> Describe declarations without loading a SWAN grid; no quantity exchange is implemented yet.
   subroutine get_capabilities(meshes, quantities)
      type(mesh_t), dimension(:), allocatable, intent(out) :: meshes !< Declared meshes.
      type(quantity_t), dimension(:), allocatable, intent(out) :: quantities !< Empty until data exchange is implemented.

      meshes = [WAVE_MESH_2D]
      allocate (quantities(0))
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

      ! pseudo code: write the wave results to preCICE (not implemented yet)
      call precicef_get_max_time_step_size(max_timestep)
      call precicef_advance(max_timestep)
   end subroutine precice_adapter_write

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
