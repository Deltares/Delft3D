module m_test_wave_precice_adapter
   use assertions_gtest
   use, intrinsic :: iso_c_binding, only: c_int

   implicit none(type, external)

contains

   !$gtest
   !> Check that enabling the facade is reflected by the enabled flag.
   subroutine test_wave_precice_facade_enable() bind(C)
      use wave_precice_adapter_facade, only: precice_adapter_enable, precice_adapter_is_enabled

      call precice_adapter_enable()

      call f90_expect_true(precice_adapter_is_enabled(), "Facade must be enabled after enabling")
   end subroutine test_wave_precice_facade_enable

   !$gtest
   !> Check that the facade owns a single builder that keeps the values set through it.
   subroutine test_wave_precice_facade_builder() bind(C)
      use wave_precice_adapter_facade, only: precice_adapter_get_builder, precice_adapter_builder_t

      class(precice_adapter_builder_t), pointer :: builder
      class(precice_adapter_builder_t), pointer :: same_builder

      builder => precice_adapter_get_builder()
      call builder%set_name("D-Waves")
      call builder%set_config_file("precice_config.xml")
      call builder%set_mpi_rank(2_c_int, 4_c_int)
      call builder%set_mpi_communicator(7_c_int)

      same_builder => precice_adapter_get_builder()
      call f90_expect_true(associated(builder, same_builder), "Facade must always return the same builder")
      call f90_expect_streq(same_builder%name, "D-Waves", "Builder must keep the participant name")
      call f90_expect_streq(same_builder%config_file, "precice_config.xml", "Builder must keep the config file")
      call f90_expect_eq(same_builder%my_rank, 2, "Builder must keep the rank")
      call f90_expect_eq(same_builder%number_of_ranks, 4, "Builder must keep the number of ranks")
      call f90_expect_eq(same_builder%communicator, 7, "Builder must keep the communicator")
      call f90_expect_true(same_builder%is_communicator_set, "Builder must flag the communicator as set")
   end subroutine test_wave_precice_facade_builder

   !$gtest
   !> Check that the facade lazily builds a single adapter from the builder settings.
   subroutine test_wave_precice_facade_adapter() bind(C)
      use wave_precice_adapter_facade, only: precice_adapter_get_builder, precice_adapter_get_adapter, &
                                             precice_adapter_builder_t, precice_adapter_interface_t
      use wave_precice_adapter, only: precice_adapter_t

      class(precice_adapter_builder_t), pointer :: builder
      class(precice_adapter_interface_t), pointer :: adapter
      class(precice_adapter_interface_t), pointer :: same_adapter

      builder => precice_adapter_get_builder()
      call builder%set_name("D-Waves")
      call builder%set_config_file("precice_config.xml")
      call builder%set_mpi_rank(2_c_int, 4_c_int)
      call builder%set_mpi_communicator(7_c_int)

      adapter => precice_adapter_get_adapter()
      same_adapter => precice_adapter_get_adapter()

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
         call f90_expect_true(.false., "Facade must build a precice_adapter_t")
      end select
   end subroutine test_wave_precice_facade_adapter

end module m_test_wave_precice_adapter
