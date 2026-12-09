!> @file adapter.F90
!! @brief preCICE adapter implementation for D-Waves.
!!
!! This module implements a concrete adapter that extends the
!! `precice_adapter_interface_t` and provides routines to construct,
!! initialize, update (advance) and finalize a preCICE coupling instance.
!! It is a stripped down copy of the D-Flow FM adapter: it contains no meshes
!! and no reading or writing of model data yet.
module wave_precice_adapter
   use wave_precice_adapter_interface, only: precice_adapter_interface_t
   use precision, only: dp
   use, intrinsic :: iso_c_binding, only: c_int, c_char, c_double

   implicit none(type, external)

   private
   public :: precice_adapter_t

   !> Concrete preCICE adapter implementation.
   !! Extends `precice_adapter_interface_t`.
   type, extends(precice_adapter_interface_t) :: precice_adapter_t
      character(kind=c_char, len=:), allocatable :: config_file
      character(kind=c_char, len=:), allocatable :: name
      logical :: is_communicator_set = .false.
      integer(kind=c_int) :: communicator
      integer(kind=c_int) :: my_rank = 0_c_int
      integer(kind=c_int) :: number_of_ranks = 1_c_int
      real(kind=dp) :: summed_time_progress !> Cumulative time progress since the last preCICE advance, used to determine when to call precicef_advance.
   contains
      procedure :: initialize => precice_adapter_initialize
      procedure :: update => precice_adapter_update
      procedure :: finalize => precice_adapter_finalize
   end type precice_adapter_t

   !> Constructor interface for `precice_adapter_t`.
   interface precice_adapter_t
      procedure :: precice_adapter_constructor
   end interface

contains

   !===========================================================================
   !> Constructor for `precice_adapter_t`.
   !! Allocates and populates a new adapter instance with the provided settings.
   !! @return pointer to newly allocated `precice_adapter_t` instance.
   function precice_adapter_constructor(config_file, name, is_communicator_set, communicator, my_rank, number_of_ranks) result(adapter_instance)
      use, intrinsic :: iso_c_binding, only: c_int, c_char

      implicit none(type, external)

      character(kind=c_char, len=*), intent(in) :: config_file
      character(kind=c_char, len=*), intent(in) :: name
      logical, intent(in) :: is_communicator_set
      integer(kind=c_int), intent(in) :: communicator
      integer(kind=c_int), intent(in) :: my_rank
      integer(kind=c_int), intent(in) :: number_of_ranks
      type(precice_adapter_t), pointer :: adapter_instance

      allocate (adapter_instance)
      adapter_instance%config_file = config_file
      adapter_instance%name = name
      adapter_instance%is_communicator_set = is_communicator_set
      adapter_instance%my_rank = my_rank
      adapter_instance%number_of_ranks = number_of_ranks
      adapter_instance%communicator = communicator
   end function precice_adapter_constructor

   !===========================================================================
   !> Initialize the preCICE adapter and preCICE participant.
   !! Creates the preCICE participant (with or without communicator) and calls preCICE initialize.
   subroutine precice_adapter_initialize(self)
      use precice, only: precicef_initialize, precicef_create_with_communicator, precicef_create
      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self

      if (self%is_communicator_set) then
         call precicef_create_with_communicator(self%name, self%config_file, self%my_rank, &
                                                self%number_of_ranks, self%communicator, len(self%name), &
                                                len(self%config_file))
      else
         call precicef_create(self%name, self%config_file, self%my_rank, self%number_of_ranks, &
                              len(self%name), len(self%config_file))
      end if

      call precicef_initialize()
      self%summed_time_progress = 0.0_dp
   end subroutine precice_adapter_initialize

   !===========================================================================
   !> Advance the coupling when the accumulated model_time reaches the preCICE time_window.
   !! Accumulate timesteps and advance preCICE if the preCICE time_window is reached.
   subroutine precice_adapter_update(self, timestep)
      use precice, only: precicef_get_max_time_step_size, precicef_advance, precicef_is_coupling_ongoing
      use precision, only: dp
      use MessageHandling, only: mess, LEVEL_ERROR

      implicit none(type, external)

      class(precice_adapter_t), intent(inout) :: self
      real(kind=dp), intent(in) :: timestep

      real(kind=c_double), parameter :: min_user_timestep = 1.0_dp !< Minimum allowed user timestep
      real(kind=c_double), parameter :: eps = 1.0e-5_dp !< Tolerance for comparing summed_time_progress with max_timestep
      integer(kind=c_int) :: is_ongoing
      real(kind=c_double) :: max_timestep

      call precicef_is_coupling_ongoing(is_ongoing)
      if (is_ongoing == 0) then
         return ! Skip if the connection is no longer ongoing.
      end if

      ! Update summed time progress and check if we need to advance preCICE
      call precicef_get_max_time_step_size(max_timestep)
      self%summed_time_progress = self%summed_time_progress + timestep
      if (self%summed_time_progress > max_timestep + min_user_timestep) then
         call mess(LEVEL_ERROR, "Summed user time steps are beyond the preCICE coupling window!")
         return
      end if
      if (self%summed_time_progress > max_timestep - eps) then
         call precicef_advance(max_timestep)
         ! Reset summed_time_progress after advancing
         self%summed_time_progress = 0.0_dp
      else
         write (*, *) "Not advancing preCICE yet, summed_time_progress = ", self%summed_time_progress, " max_timestep = ", max_timestep
      end if

   end subroutine precice_adapter_update

   !===========================================================================
   !> Finalize the preCICE adapter and perform preCICE shutdown.
   subroutine precice_adapter_finalize(self)
      use precice, only: precicef_finalize
      implicit none(type, external)
      class(precice_adapter_t), intent(inout) :: self

      if (loc(self) >= 0) continue ! Suppress unused error.

      call precicef_finalize()
   end subroutine precice_adapter_finalize

end module wave_precice_adapter
