module test_fourier_running_mean
   use assertions_gtest, only: f90_expect_near, f90_expect_true
   use precision, only: hp, sp
   use running_mean_wrapper, only: TRunningMean, TRunningMeanMeta, init_running_mean_admin, init_running_mean, update_runsum
   implicit none

contains

   !$gtest
   subroutine test_distinct_constituents_and_shared_requests() bind(C)
      type(TRunningMeanMeta) :: meta
      type(TRunningMean), pointer :: salt, salt_min, temperature, tracer
      logical :: ready
      real(kind=sp) :: sum2mean

      call init_running_mean_admin()
      meta%fieldname = 'r1'
      meta%nx = 2
      meta%nd = 2
      meta%tstart = 0.0_hp
      meta%tstop = 10.0_hp
      meta%ti_fou = 1.0_hp
      meta%constituent_number = 1
      call init_running_mean(salt, meta)
      call init_running_mean(salt_min, meta)
      meta%constituent_number = 2
      call init_running_mean(temperature, meta)
      meta%constituent_number = 3
      call init_running_mean(tracer, meta)

      call f90_expect_true(associated(salt, salt_min), 'Requests for the same constituent should share a buffer')
      call f90_expect_true(.not. associated(salt, temperature), 'Salt and temperature must have separate buffers')
      call f90_expect_true(.not. associated(temperature, tracer), 'Different tracers must have separate buffers')

      call update_runsum(salt, [10.0_hp, 20.0_hp], ready, sum2mean, 1.0_hp)
      call update_runsum(salt_min, [10.0_hp, 20.0_hp], ready, sum2mean, 1.0_hp)
      call update_runsum(temperature, [30.0_hp, 40.0_hp], ready, sum2mean, 1.0_hp)
      call update_runsum(tracer, [50.0_hp, 60.0_hp], ready, sum2mean, 1.0_hp)
      call update_runsum(salt, [12.0_hp, 22.0_hp], ready, sum2mean, 2.0_hp)
      call update_runsum(salt_min, [12.0_hp, 22.0_hp], ready, sum2mean, 2.0_hp)
      call update_runsum(temperature, [32.0_hp, 42.0_hp], ready, sum2mean, 2.0_hp)
      call update_runsum(tracer, [52.0_hp, 62.0_hp], ready, sum2mean, 2.0_hp)

      call f90_expect_true(ready, 'Running mean should be ready after two samples')
      call f90_expect_near(real(salt%runsum%state, hp) * 0.5_hp, [11.0_hp, 21.0_hp], 1.0e-6_hp)
      call f90_expect_near(real(temperature%runsum%state, hp) * 0.5_hp, [31.0_hp, 41.0_hp], 1.0e-6_hp)
      call f90_expect_near(real(tracer%runsum%state, hp) * 0.5_hp, [51.0_hp, 61.0_hp], 1.0e-6_hp)

      if (.not. associated(tracer, salt) .and. .not. associated(tracer, temperature)) then
         deallocate (tracer%runsum, tracer)
      end if
      if (.not. associated(temperature, salt)) then
         deallocate (temperature%runsum, temperature)
      end if
      nullify (salt_min)
      deallocate (salt%runsum, salt)
   end subroutine test_distinct_constituents_and_shared_requests
end module test_fourier_running_mean
