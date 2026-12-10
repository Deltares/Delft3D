module m_test_wave_precice_adapter
   use assertions_gtest
   use, intrinsic :: iso_c_binding, only: c_int

   implicit none(type, external)

contains

   !$gtest
   !> Check that enabling the facade is reflected by the enabled flag.
   subroutine test_wave_precice_facade_enable() bind(C)
      use precice_adapter_facade, only: precice_adapter_enable, precice_adapter_is_enabled

      call precice_adapter_enable()

      call f90_expect_true(precice_adapter_is_enabled(), "Facade must be enabled after enabling")
   end subroutine test_wave_precice_facade_enable

   !$gtest
   !> Check that the facade keeps a single adapter that was built from the builder settings.
   subroutine test_wave_precice_facade_adapter() bind(C)
      use precice_adapter_facade, only: precice_adapter_set_adapter, precice_adapter_get_adapter, precice_adapter_interface_t
      use wave_precice_adapter_builder, only: precice_adapter_builder_t
      use wave_precice_adapter, only: precice_adapter_t

      type(precice_adapter_builder_t) :: builder
      class(precice_adapter_interface_t), pointer :: built_adapter
      class(precice_adapter_interface_t), pointer :: adapter
      class(precice_adapter_interface_t), pointer :: same_adapter

      call builder%set_name("D-Waves")
      call builder%set_config_file("precice_config.xml")
      call builder%set_mpi_rank(2_c_int, 4_c_int)
      call builder%set_mpi_communicator(7_c_int)
      built_adapter => builder%build()
      call precice_adapter_set_adapter(built_adapter)

      adapter => precice_adapter_get_adapter()
      same_adapter => precice_adapter_get_adapter()

      call f90_expect_true(associated(adapter, built_adapter), "Facade must hold the registered adapter")
      call f90_expect_true(associated(adapter, same_adapter), "Facade must always return the same adapter")
      select type (adapter)
      type is (precice_adapter_t)
         call f90_expect_streq(adapter%name, "D-Waves", "Adapter must get the participant name")
         call f90_expect_streq(adapter%config_file, "precice_config.xml", "Adapter must get the config file")
         call f90_expect_eq(adapter%my_rank, 2, "Adapter must get the rank")
         call f90_expect_eq(adapter%number_of_ranks, 4, "Adapter must get the number of ranks")
         call f90_expect_eq(adapter%communicator, 7, "Adapter must get the communicator")
         call f90_expect_true(adapter%is_communicator_set, "Adapter must get the communicator flag")
      class default
         call f90_expect_true(.false., "Facade must hold a precice_adapter_t")
      end select
   end subroutine test_wave_precice_facade_adapter

   !$gtest
   !> Check that an adapter without MPI settings gets the default (non-MPI) values.
   subroutine test_wave_precice_builder_defaults() bind(C)
      use precice_adapter_facade, only: precice_adapter_interface_t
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
      class default
         call f90_expect_true(.false., "Builder must build a precice_adapter_t")
      end select
      deallocate (built_adapter)
   end subroutine test_wave_precice_builder_defaults

end module m_test_wave_precice_adapter
