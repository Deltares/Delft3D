module m_test_wave_precice_adapter
   use assertions_gtest
   use precice_adapter_interface, only: precice_adapter_interface_t
   use precision, only: dp
   use, intrinsic :: iso_c_binding, only: c_int

   implicit none(type, external)

   integer :: finalize_count = 0
   integer :: deallocate_after_finalize_count = 0

   type, extends(precice_adapter_interface_t) :: test_adapter_t
      logical :: initialized = .false.
      logical :: should_fail = .false.
      logical :: ongoing = .true.
      real(kind=dp) :: window_size = 10.0_dp
      real(kind=dp) :: summed_time_progress = 0.0_dp
      integer :: read_count = 0
      integer :: write_count = 0
   contains
      procedure :: initialize => test_adapter_initialize
      procedure :: check_sync_moment => test_adapter_check_sync_moment
      procedure :: read_data => test_adapter_read_data
      procedure :: write_data => test_adapter_write_data
      procedure :: finalize => test_adapter_finalize
      final :: test_adapter_destroy
   end type test_adapter_t

contains

   !$gtest
   !> Wave-write declarations are available without constructing an adapter or loading a SWAN grid.
   subroutine test_wave_precice_capability_declarations() bind(C)
      use wave_precice_adapter, only: get_capabilities
      use precice_adapter_capabilities, only: mesh_t, quantity_t, DIRECTION_WRITE
      type(mesh_t), dimension(:), allocatable :: meshes
      type(quantity_t), dimension(:), allocatable :: quantities
      character(len=50), dimension(8), parameter :: EXPECTED_NAMES = [character(len=50) :: &
         'wave_significant_height_vector_from_direction', 'wave_estimated_peak_period', 'wave_force', &
         'wave_forcing_term_in_water_body', 'wave_mass_flux', 'wave_orbital_velocity', &
         'wave_dissipation_surface_breaking', 'wave_dissipation_whitecapping']
      integer :: i

      call get_capabilities(meshes, quantities)
      call f90_expect_eq(size(meshes), 1, 'Mesh metadata is available without a SWAN grid')
      call f90_expect_streq(trim(meshes(1)%name), 'dwaves_2d_nodes', 'Declared first-grid mesh')
      call f90_expect_eq(meshes(1)%dimensions, 2, 'The wave mesh is two-dimensional')
      call f90_expect_true(meshes(1)%provided, 'D-Waves provides its mesh')
      call f90_expect_false(any(meshes%is_active), 'Export does not activate the mesh')
      call f90_expect_eq(size(quantities), size(EXPECTED_NAMES), 'All eight wave writes are exported')
      call f90_expect_false(any(quantities%is_active), 'Export does not activate wave writes')
      call f90_expect_true(all(quantities%mesh_name == meshes(1)%name), 'Every write references the wave mesh')
      call f90_expect_true(all(quantities%direction == DIRECTION_WRITE), 'Only wave writes are declared')
      do i = 1, size(EXPECTED_NAMES)
         call f90_expect_eq(count(quantities%standard_name == EXPECTED_NAMES(i)), 1, &
                            'Each implemented wave quantity is exported exactly once')
      end do
   end subroutine test_wave_precice_capability_declarations

   subroutine test_adapter_initialize(self, success)
      class(test_adapter_t), intent(inout) :: self
      logical, intent(out) :: success
      success = .not. self%should_fail
      self%initialized = success
   end subroutine test_adapter_initialize

   subroutine test_adapter_check_sync_moment(self, timestep, is_sync_moment)
      class(test_adapter_t), intent(inout) :: self
      real(kind=dp), intent(in) :: timestep
      logical, intent(out) :: is_sync_moment
      is_sync_moment = .false.
      if (.not. self%ongoing) then
         return
      end if
      self%summed_time_progress = self%summed_time_progress + timestep
      is_sync_moment = self%summed_time_progress >= self%window_size
   end subroutine test_adapter_check_sync_moment

   subroutine test_adapter_read_data(self)
      class(test_adapter_t), intent(inout) :: self
      self%read_count = self%read_count + 1
   end subroutine test_adapter_read_data

   subroutine test_adapter_write_data(self)
      class(test_adapter_t), intent(inout) :: self
      self%write_count = self%write_count + 1
      self%summed_time_progress = 0.0_dp
   end subroutine test_adapter_write_data

   subroutine test_adapter_finalize(self)
      class(test_adapter_t), intent(inout) :: self
      self%initialized = .false.
      finalize_count = finalize_count + 1
   end subroutine test_adapter_finalize

   subroutine test_adapter_destroy(self)
      type(test_adapter_t), intent(inout) :: self
      if (.not. self%initialized) then
         deallocate_after_finalize_count = deallocate_after_finalize_count + 1
      end if
   end subroutine test_adapter_destroy

   !$gtest
   !> Check that lifecycle operations are no-ops while disabled and that enabling sets the flag.
   subroutine test_wave_precice_facade_enable() bind(C)
      use precice_adapter_facade, only: precice_adapter_enable, precice_adapter_is_enabled, &
                                        precice_adapter_initialize, precice_adapter_check_sync_moment, &
                                        precice_adapter_read, precice_adapter_write, precice_adapter_finalize
      use MessageHandling, only: SetMessageHandling, mess_level_count, LEVEL_FATAL

      integer :: status

      if (.not. precice_adapter_is_enabled()) then
         call SetMessageHandling(reset_counters=.true.)
         status = 0
         call precice_adapter_initialize(status, 21)
         call f90_expect_eq(status, 0, "Disabled initialization must succeed")
         call precice_adapter_check_sync_moment(1.0_dp)
         call precice_adapter_read()
         call precice_adapter_write()
         call precice_adapter_finalize()
         call f90_expect_eq(mess_level_count(LEVEL_FATAL), 0, "Disabled facade lifecycle must not report a fatal error")
      end if

      call precice_adapter_enable()

      call f90_expect_true(precice_adapter_is_enabled(), "Facade must be enabled after enabling")
   end subroutine test_wave_precice_facade_enable

   !$gtest
   !> Check that the builder settings are passed to the adapter.
   subroutine test_wave_precice_builder_settings() bind(C)
      use wave_precice_adapter_builder, only: precice_adapter_builder_t
      use wave_precice_adapter, only: precice_adapter_t, get_capabilities
      use precice_adapter_capabilities, only: mesh_t, quantity_t

      type(precice_adapter_builder_t) :: builder
      class(precice_adapter_interface_t), pointer :: built_adapter
      type(mesh_t), dimension(:), allocatable :: meshes
      type(quantity_t), dimension(:), allocatable :: declarations, runtime_quantities

      call builder%set_name("D-Waves")
      call builder%set_config_file("precice_config.xml")
      call builder%set_mpi_rank(2_c_int, 4_c_int)
      call builder%set_mpi_communicator(7_c_int)
      built_adapter => builder%build()

      select type (adapter => built_adapter)
      type is (precice_adapter_t)
         call f90_expect_streq(adapter%name, "D-Waves", "Adapter must get the participant name")
         call f90_expect_streq(adapter%config_file, "precice_config.xml", "Adapter must get the config file")
         call f90_expect_eq(adapter%my_rank, 2, "Adapter must get the rank")
         call f90_expect_eq(adapter%number_of_ranks, 4, "Adapter must get the number of ranks")
         call f90_expect_eq(adapter%communicator, 7, "Adapter must get the communicator")
         call f90_expect_true(adapter%is_communicator_set, "Adapter must get the communicator flag")
         runtime_quantities = [adapter%quantities%height_from, adapter%quantities%period, adapter%quantities%force, &
                               adapter%quantities%body_force, adapter%quantities%mass_flux, &
                               adapter%quantities%orbital_velocity, adapter%quantities%diss_breaking, &
                               adapter%quantities%diss_whitecapping]
         call get_capabilities(meshes, declarations)
         call f90_expect_true(all(runtime_quantities%is_active), 'Runtime construction enables all existing wave writes')
         call f90_expect_false(any(declarations%is_active), 'Runtime activation does not change exported declarations')
         call f90_expect_true(all(runtime_quantities%standard_name == declarations%standard_name), &
                              'Runtime and exported quantities use the same names')
         call f90_expect_true(all(runtime_quantities%mesh_name == declarations%mesh_name), &
                              'Runtime and exported quantities declare the same mesh')
         call f90_expect_true(all(runtime_quantities%direction == declarations%direction), &
                              'Runtime and exported quantities declare the same direction')
      class default
         call f90_expect_true(.false., "Builder must build a precice_adapter_t")
      end select
      deallocate (built_adapter)
   end subroutine test_wave_precice_builder_settings

   !$gtest
   !> Check facade lifecycle operations, including re-registration.
   subroutine test_wave_precice_facade_finalize() bind(C)
      use precice_adapter_facade, only: precice_adapter_enable, precice_adapter_register, &
                                        precice_adapter_initialize, precice_adapter_check_sync_moment, &
                                        precice_adapter_read, precice_adapter_write, precice_adapter_finalize

      class(precice_adapter_interface_t), pointer :: adapter
      integer :: status

      finalize_count = 0
      deallocate_after_finalize_count = 0
      call precice_adapter_enable()
      allocate (test_adapter_t :: adapter)
      call precice_adapter_register(adapter)
      status = 0
      call precice_adapter_initialize(status, 21)
      call f90_expect_eq(status, 0, "Facade must report successful initialization")
      call precice_adapter_check_sync_moment(10.0_dp)
      call precice_adapter_write()
      call precice_adapter_read()
      select type (adapter)
      type is (test_adapter_t)
         call f90_expect_true(adapter%initialized, "Facade must initialize the adapter")
         call f90_expect_eq(adapter%write_count, 1, "Facade must write at the synchronization moment")
         call f90_expect_eq(adapter%read_count, 1, "Facade must read at the synchronization moment")
      class default
         call f90_expect_true(.false., "Facade must hold the test adapter")
      end select
      nullify (adapter)
      call precice_adapter_finalize()

      call f90_expect_eq(finalize_count, 1, "Facade must finalize the adapter")
      call f90_expect_eq(deallocate_after_finalize_count, 1, "Facade must deallocate the finalized adapter")

      allocate (test_adapter_t :: adapter)
      call precice_adapter_register(adapter)
      call precice_adapter_initialize(status, 21)
      call f90_expect_eq(status, 0, "Facade must initialize the replacement adapter")
      nullify (adapter)
      call precice_adapter_finalize()
      call f90_expect_eq(finalize_count, 2, "Facade must allow a new adapter after finalization")
      call f90_expect_eq(deallocate_after_finalize_count, 2, "Facade must deallocate the new adapter")
   end subroutine test_wave_precice_facade_finalize

   !$gtest
   !> Check that read and write only act at a synchronization moment and that the time restarts after a write.
   subroutine test_wave_precice_facade_sync_moment() bind(C)
      use precice_adapter_facade, only: precice_adapter_enable, precice_adapter_register, &
                                        precice_adapter_initialize, precice_adapter_check_sync_moment, &
                                        precice_adapter_read, &
                                        precice_adapter_write, precice_adapter_finalize

      class(precice_adapter_interface_t), pointer :: adapter
      class(precice_adapter_interface_t), pointer :: adapter_view
      integer :: status

      call precice_adapter_enable()
      allocate (test_adapter_t :: adapter)
      adapter_view => adapter
      call precice_adapter_register(adapter)
      status = 0
      call precice_adapter_initialize(status, 21)

      call precice_adapter_check_sync_moment(4.0_dp)
      call precice_adapter_write()
      call precice_adapter_read()
      call expect_exchange_counts(adapter_view, 0, 0, "Four of ten seconds is not a synchronization moment")

      call precice_adapter_check_sync_moment(6.0_dp)
      call precice_adapter_write()
      call precice_adapter_read()
      call expect_exchange_counts(adapter_view, 1, 1, "Ten of ten seconds is a synchronization moment")

      call precice_adapter_check_sync_moment(4.0_dp)
      call precice_adapter_write()
      call precice_adapter_read()
      call expect_exchange_counts(adapter_view, 1, 1, "The summed time must restart after a write")

      select type (adapter_view)
      type is (test_adapter_t)
         adapter_view%ongoing = .false.
      end select
      call precice_adapter_check_sync_moment(6.0_dp)
      call precice_adapter_write()
      call precice_adapter_read()
      call expect_exchange_counts(adapter_view, 1, 1, "A finished coupling has no synchronization moment")

      nullify (adapter, adapter_view)
      call precice_adapter_finalize()
   end subroutine test_wave_precice_facade_sync_moment

   !> Check the number of writes and reads of the test adapter.
   subroutine expect_exchange_counts(adapter, expected_writes, expected_reads, message)
      class(precice_adapter_interface_t), intent(in) :: adapter
      integer, intent(in) :: expected_writes
      integer, intent(in) :: expected_reads
      character(len=*), intent(in) :: message

      select type (adapter)
      type is (test_adapter_t)
         call f90_expect_eq(adapter%write_count, expected_writes, message//": writes")
         call f90_expect_eq(adapter%read_count, expected_reads, message//": reads")
      class default
         call f90_expect_true(.false., "Facade must hold the test adapter")
      end select
   end subroutine expect_exchange_counts

   !$gtest
   !> Check cleanup before registration and after an adapter initialization failure.
   subroutine test_wave_precice_facade_failed_initialization() bind(C)
      use precice_adapter_facade, only: precice_adapter_enable, precice_adapter_register, &
                                        precice_adapter_initialize, precice_adapter_check_sync_moment, &
                                        precice_adapter_read, precice_adapter_finalize
      use MessageHandling, only: SetMessageHandling, mess_level_count, LEVEL_FATAL

      class(precice_adapter_interface_t), pointer :: adapter
      integer :: status

      finalize_count = 0
      deallocate_after_finalize_count = 0
      call SetMessageHandling(reset_counters=.true.)
      call precice_adapter_enable()
      call precice_adapter_finalize()
      call f90_expect_eq(mess_level_count(LEVEL_FATAL), 0, "Cleanup without an adapter must not report a fatal error")
      status = 42
      call precice_adapter_initialize(status, 21)
      call f90_expect_eq(status, 42, "Initialization must preserve an existing model error")
      call f90_expect_eq(mess_level_count(LEVEL_FATAL), 0, "An existing model error must not trigger an adapter error")
      status = 0
      call precice_adapter_initialize(status, 21)
      call f90_expect_eq(status, 21, "Initialization without an adapter must fail")
      call f90_expect_eq(mess_level_count(LEVEL_FATAL), 1, "Initialization without an adapter must report a fatal error")
      call SetMessageHandling(reset_counters=.true.)

      allocate (test_adapter_t :: adapter)
      call precice_adapter_register(adapter)
      status = 42
      call precice_adapter_initialize(status, 21)
      select type (adapter)
      type is (test_adapter_t)
         call f90_expect_false(adapter%initialized, "An existing model error must skip adapter initialization")
         adapter%should_fail = .true.
      end select
      call f90_expect_eq(status, 42, "An existing model error must be preserved with a registered adapter")
      status = 0
      call precice_adapter_initialize(status, 21)
      call f90_expect_eq(status, 21, "Facade must report adapter initialization failure")
      call precice_adapter_check_sync_moment(10.0_dp)
      call f90_expect_eq(mess_level_count(LEVEL_FATAL), 1, "Checking a failed adapter must report a fatal error")
      call precice_adapter_read()
      select type (adapter)
      type is (test_adapter_t)
         call f90_expect_eq(adapter%read_count, 0, "A failed adapter must not be read")
      end select
      call f90_expect_eq(mess_level_count(LEVEL_FATAL), 1, "Reading a failed adapter must be a silent no-op")
      call SetMessageHandling(reset_counters=.true.)
      nullify (adapter)
      call precice_adapter_finalize()
      call precice_adapter_finalize()
      call f90_expect_eq(finalize_count, 1, "Failed adapter must be finalized only once")
      call f90_expect_eq(deallocate_after_finalize_count, 1, "Failed adapter must be deallocated")
      call f90_expect_eq(mess_level_count(LEVEL_FATAL), 0, "Repeated cleanup must not report a fatal error")
   end subroutine test_wave_precice_facade_failed_initialization

   !$gtest
   !> Check that an adapter without MPI settings gets the default (non-MPI) values.
   subroutine test_wave_precice_builder_defaults() bind(C)
      use wave_precice_adapter_builder, only: precice_adapter_builder_t
      use wave_precice_adapter, only: precice_adapter_t

      type(precice_adapter_builder_t) :: builder
      class(precice_adapter_interface_t), pointer :: built_adapter

      call builder%set_name("D-Waves")
      call builder%set_config_file("precice_config.xml")
      built_adapter => builder%build()

      select type (built_adapter)
      type is (precice_adapter_t)
         call f90_expect_false(built_adapter%is_communicator_set, "Without MPI settings no communicator must be set")
         call f90_expect_eq(built_adapter%my_rank, 0, "Default rank must be 0")
         call f90_expect_eq(built_adapter%number_of_ranks, 1, "Default number of ranks must be 1")
         call built_adapter%finalize()
         call built_adapter%finalize()
      class default
         call f90_expect_true(.false., "Builder must build a precice_adapter_t")
      end select
      deallocate (built_adapter)
   end subroutine test_wave_precice_builder_defaults

end module m_test_wave_precice_adapter
