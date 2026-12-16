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
      real(kind=dp) :: elapsed = 0.0_dp
   contains
      procedure :: initialize => test_adapter_initialize
      procedure :: update => test_adapter_update
      procedure :: finalize => test_adapter_finalize
      final :: test_adapter_destroy
   end type test_adapter_t

contains

   subroutine test_adapter_initialize(self, success)
      class(test_adapter_t), intent(inout) :: self
      logical, intent(out) :: success
      success = .not. self%should_fail
      self%initialized = success
   end subroutine test_adapter_initialize

   subroutine test_adapter_update(self, timestep)
      class(test_adapter_t), intent(inout) :: self
      real(kind=dp), intent(in) :: timestep
      self%elapsed = self%elapsed + timestep
   end subroutine test_adapter_update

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
                                        precice_adapter_initialize, precice_adapter_update, precice_adapter_finalize
      use MessageHandling, only: SetMessageHandling, mess_level_count, LEVEL_FATAL

      integer :: status

      if (.not. precice_adapter_is_enabled()) then
         call SetMessageHandling(reset_counters=.true.)
         status = 0
         call precice_adapter_initialize(status, 21)
         call f90_expect_eq(status, 0, "Disabled initialization must succeed")
         call precice_adapter_update(1.0_dp)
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
      use wave_precice_adapter, only: precice_adapter_t

      type(precice_adapter_builder_t) :: builder
      class(precice_adapter_interface_t), pointer :: built_adapter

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
      class default
         call f90_expect_true(.false., "Builder must build a precice_adapter_t")
      end select
      deallocate (built_adapter)
   end subroutine test_wave_precice_builder_settings

   !$gtest
   !> Check facade lifecycle operations, including re-registration.
   subroutine test_wave_precice_facade_finalize() bind(C)
      use precice_adapter_facade, only: precice_adapter_enable, precice_adapter_register, &
                                        precice_adapter_initialize, precice_adapter_update, precice_adapter_finalize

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
      call precice_adapter_update(2.5_dp)
      select type (adapter)
      type is (test_adapter_t)
         call f90_expect_true(adapter%initialized, "Facade must initialize the adapter")
         call f90_expect_near(adapter%elapsed, 2.5_dp, 1.0e-12_dp, "Facade must forward the timestep")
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
   !> Check cleanup before registration and after an adapter initialization failure.
   subroutine test_wave_precice_facade_failed_initialization() bind(C)
      use precice_adapter_facade, only: precice_adapter_enable, precice_adapter_register, &
                                        precice_adapter_initialize, precice_adapter_update, precice_adapter_finalize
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
      call precice_adapter_update(2.5_dp)
      select type (adapter)
      type is (test_adapter_t)
         call f90_expect_near(adapter%elapsed, 0.0_dp, 1.0e-12_dp, "A failed adapter must not be updated")
      end select
      call f90_expect_eq(mess_level_count(LEVEL_FATAL), 1, "Updating a failed adapter must report a fatal error")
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
