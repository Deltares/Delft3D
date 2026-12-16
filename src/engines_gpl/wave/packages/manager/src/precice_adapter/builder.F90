!> @file builder.F90
!! @brief Builder for D-Waves preCICE adapter instances.
module wave_precice_adapter_builder
   use wave_precice_adapter, only: precice_adapter_t
   use, intrinsic :: iso_c_binding, only: c_int, c_char, c_double

   implicit none(type, external)

   private
   public :: precice_adapter_builder_t

   !> @brief Stores settings used to construct a preCICE adapter.
   type :: precice_adapter_builder_t
      character(kind=c_char, len=:), allocatable :: config_file !< Path to the preCICE configuration file.
      character(kind=c_char, len=:), allocatable :: name !< preCICE participant name.
      character(kind=c_char, len=:), allocatable :: mesh_2d_name !< Name of the 2D mesh with the D-Waves grid points.
      character(kind=c_char, len=:), allocatable :: sources_sinks_mesh_name !< Name of the (dummy) sources/sinks mesh that D-Flow FM expects.
      real(kind=c_double), dimension(:), allocatable :: mesh_2d_coordinates !< Mesh coordinates: x1,y1,x2,y2,...,xN,yN
      integer(kind=c_int) :: mesh_2d_size = 0_c_int !< Number of vertices in the 2D mesh.
      integer(kind=c_int) :: my_rank = 0_c_int !< Rank of this process.
      integer(kind=c_int) :: number_of_ranks = 1_c_int !< Number of processes.
      integer(kind=c_int) :: communicator = 0_c_int !< MPI communicator.
      logical :: is_communicator_set = .false. !< Whether MPI settings have been supplied.
   contains
      !> @brief Set the preCICE configuration file path.
      !! @param[in] config_file Path to the preCICE configuration file.
      procedure :: set_config_file => builder_set_config_file
      !> @brief Set the preCICE participant name.
      !! @param[in] name Participant name.
      procedure :: set_name => builder_set_name
      !> @brief Set the 2D mesh with the D-Waves grid points.
      !! @param[in] mesh_2d_name Name of the mesh in the preCICE configuration.
      !! @param[in] x x-coordinates of the grid points.
      !! @param[in] y y-coordinates of the grid points.
      procedure :: set_mesh_2d => builder_set_mesh_2d
      !> @brief Set the name of the sources/sinks mesh.
      !! @param[in] sources_sinks_mesh_name Name of the mesh in the preCICE configuration.
      procedure :: set_sources_sinks_mesh_name => builder_set_sources_sinks_mesh_name
      !> @brief Set the MPI rank and process count.
      !! @param[in] my_rank Rank of this process.
      !! @param[in] number_of_ranks Number of processes.
      procedure :: set_mpi_rank => builder_set_mpi_rank
      !> @brief Set the MPI communicator.
      !! @param[in] communicator MPI communicator.
      procedure :: set_mpi_communicator => builder_set_mpi_communicator
      !> @brief Construct an adapter using the stored settings.
      procedure :: build => builder_build
   end type

   !> @brief Constructor interface for the adapter builder.
   interface precice_adapter_builder_t
      procedure :: precice_adapter_builder_constructor
   end interface

contains

   !> @brief Create an empty adapter builder.
   !! @return Pointer to the newly allocated builder.
   function precice_adapter_builder_constructor() result(builder_instance)
      type(precice_adapter_builder_t), pointer :: builder_instance !< Newly allocated builder.

      allocate (builder_instance)
   end function precice_adapter_builder_constructor

   !> @brief Store the preCICE configuration file path.
   subroutine builder_set_config_file(self, config_file)
      class(precice_adapter_builder_t), intent(inout) :: self !< Builder to update.
      character(kind=c_char, len=*), intent(in) :: config_file !< Path to the preCICE configuration file.

      self%config_file = config_file
   end subroutine builder_set_config_file

   !> @brief Store the preCICE participant name.
   subroutine builder_set_name(self, name)
      class(precice_adapter_builder_t), intent(inout) :: self !< Builder to update.
      character(kind=c_char, len=*), intent(in) :: name !< Participant name.

      self%name = name
   end subroutine builder_set_name

   !> @brief Store the 2D mesh with the D-Waves grid points.
   subroutine builder_set_mesh_2d(self, mesh_2d_name, x, y)
      class(precice_adapter_builder_t), intent(inout) :: self !< Builder to update.
      character(kind=c_char, len=*), intent(in) :: mesh_2d_name !< Name of the mesh in the preCICE configuration.
      real(kind=c_double), dimension(:), intent(in) :: x !< x-coordinates of the grid points.
      real(kind=c_double), dimension(:), intent(in) :: y !< y-coordinates of the grid points.

      self%mesh_2d_name = mesh_2d_name
      self%mesh_2d_size = size(x)
      if (allocated(self%mesh_2d_coordinates)) then
         deallocate (self%mesh_2d_coordinates)
      end if
      allocate (self%mesh_2d_coordinates(2 * size(x)))
      self%mesh_2d_coordinates(1::2) = x
      self%mesh_2d_coordinates(2::2) = y
   end subroutine builder_set_mesh_2d

   !> @brief Store the name of the sources/sinks mesh.
   subroutine builder_set_sources_sinks_mesh_name(self, sources_sinks_mesh_name)
      class(precice_adapter_builder_t), intent(inout) :: self !< Builder to update.
      character(kind=c_char, len=*), intent(in) :: sources_sinks_mesh_name !< Name of the mesh in the preCICE configuration.

      self%sources_sinks_mesh_name = sources_sinks_mesh_name
   end subroutine builder_set_sources_sinks_mesh_name

   !> @brief Store the MPI rank and process count.
   subroutine builder_set_mpi_rank(self, my_rank, number_of_ranks)
      class(precice_adapter_builder_t), intent(inout) :: self !< Builder to update.
      integer(kind=c_int), intent(in) :: my_rank !< Rank of this process.
      integer(kind=c_int), intent(in) :: number_of_ranks !< Number of processes.

      self%my_rank = my_rank
      self%number_of_ranks = number_of_ranks
   end subroutine builder_set_mpi_rank

   !> @brief Store the MPI communicator.
   subroutine builder_set_mpi_communicator(self, communicator)
      class(precice_adapter_builder_t), intent(inout) :: self !< Builder to update.
      integer(kind=c_int), intent(in) :: communicator !< MPI communicator.

      self%is_communicator_set = .true.
      self%communicator = communicator
   end subroutine builder_set_mpi_communicator

   !> @brief Construct an adapter using the stored settings.
   !! @return Pointer to the newly constructed adapter.
   function builder_build(self) result(adapter_instance)
      class(precice_adapter_builder_t), intent(inout) :: self !< Builder containing the adapter settings.
      type(precice_adapter_t), pointer :: adapter_instance !< Newly constructed adapter.

      adapter_instance => precice_adapter_t(self%config_file, self%name, self%is_communicator_set, self%communicator, &
                                            self%my_rank, self%number_of_ranks, self%mesh_2d_name, self%mesh_2d_size, &
                                            self%mesh_2d_coordinates, self%sources_sinks_mesh_name)
   end function builder_build

end module wave_precice_adapter_builder
