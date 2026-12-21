module test_3d_layer_administration
   use assertions_gtest
   implicit none

contains

   !$gtest
   !> Only the wet part of each layer above the hydraulic crest contributes to pressure.
   subroutine test_effective_structure_density() bind(C)
      use precision, only: dp
      use m_flow, only: kbot, ktop, rho, rhomean, s1, zws
      use m_furu_structures, only: compute_effective_structure_density
      use m_general_structure, only: effective_crest_level

      real(kind=dp), dimension(4), target :: densities
      real(kind=dp), parameter :: tolerance = 1.0e-10_dp
      real(kind=dp), parameter, dimension(2) :: bed_levels = [-3.0_dp, -1.0_dp]
      real(kind=dp) :: crest

      kbot = [2]
      ktop = [4]
      zws = [-5.0_dp, -2.0_dp, 0.0_dp, 3.0_dp]
      s1 = [2.0_dp]
      densities = [0.0_dp, 1025.0_dp, 1015.0_dp, 1000.0_dp]
      rho => densities
      rhomean = 1001.0_dp

      crest = effective_crest_level(-2.0_dp, bed_levels, .false.)
      call f90_expect_near(compute_effective_structure_density(1, crest), 1005.0_dp, tolerance, &
                           "The higher bed leaves one metre of brackish and two metres of fresh water.")
      crest = effective_crest_level(-2.0_dp, bed_levels, .true.)
      call f90_expect_near(compute_effective_structure_density(1, crest), 1007.5_dp, tolerance, &
                           "The saline layer below the specified crest must not contribute.")
      call f90_expect_near(compute_effective_structure_density(1, 2.0_dp), rhomean, tolerance, &
                           "A crest at the water surface must give ambient density.")

      densities = 1020.0_dp
      call f90_expect_near(compute_effective_structure_density(1, -4.0_dp), 1020.0_dp, tolerance, &
                           "A uniform column must retain its 2D density.")
      ktop(1) = kbot(1) - 1
      call f90_expect_near(compute_effective_structure_density(1, -4.0_dp), rhomean, tolerance, &
                           "A column without active layers must give ambient density.")
      nullify (rho)
   end subroutine test_effective_structure_density

   !$gtest
   subroutine test_layer_height_water_level_consistency() bind(C)
      use precision, only: dp
      use m_sets01zbnd, only: sets01zbnd
      use m_flow, only: zws, s0, hs, kmx, kmxn, layertype, LAYTP_SIGMA, vol1, kbot, ktop, zslay
      use m_flowgeom, only: bl
      use m_cell_geometry, only: ndx, ba
      use fm_external_forcings_data, only: nbndz, kbndz, zbndz
      use m_boundary_condition_type, only: BOUNDARY_WATER_LEVEL
      use m_fm_icecover, only: ice_apply_pressure
      use m_sediment, only: jased
      use m_alloc, only: realloc
      real(kind=dp), parameter :: tolerance = 1e-8_dp
      integer, parameter :: number_of_boundary_points = 1
      integer, parameter :: number_of_layers = 1
      real(kind=dp), parameter :: new_water_level = 19.92_dp
      logical, target :: ice_apply_pressure_target
      real(kind=dp), parameter :: normalized_layer_thickness = 1.0_dp
      real(kind=dp), parameter :: bottom_area = 1.0_dp

      ! Test set-up
      call realloc(zws, number_of_boundary_points * (number_of_layers + 1), fill=0.0_dp, keepExisting=.false.)
      call realloc(s0, number_of_boundary_points, fill=0.0_dp, keepExisting=.false.)
      call realloc(kbndz, [6, number_of_boundary_points], fill=0, keepExisting=.false.)
      call realloc(bl, number_of_boundary_points, fill=0.0_dp, keepExisting=.false.)
      call realloc(hs, number_of_boundary_points, fill=0.0_dp, keepExisting=.false.)
      call realloc(zbndz, number_of_boundary_points, fill=0.0_dp, keepExisting=.false.)
      call realloc(vol1, number_of_boundary_points * (number_of_layers + 1), fill=0.0_dp, keepExisting=.false.)
      call realloc(kbot, number_of_boundary_points, fill=0, keepExisting=.false.)
      call realloc(ktop, number_of_boundary_points, fill=0, keepExisting=.false.)
      call realloc(kmxn, number_of_boundary_points, fill=0, keepExisting=.false.)
      call realloc(zslay, [number_of_boundary_points, 1], fill=0.0_dp, keepExisting=.false.)
      call realloc(ba, number_of_boundary_points, fill=0.0_dp, keepExisting=.false.)
      kmx = number_of_layers
      kmxn(1) = number_of_layers
      layertype = LAYTP_SIGMA
      ndx = number_of_boundary_points
      nbndz = number_of_boundary_points
      kbndz(1, 1) = 1
      zslay(1, 1) = normalized_layer_thickness
      ba(1) = bottom_area
      kbot(1) = 2
      ktop(1) = 2
      kbndz(4, 1) = BOUNDARY_WATER_LEVEL
      zbndz(1) = new_water_level
      ice_apply_pressure_target = .false.
      ice_apply_pressure => ice_apply_pressure_target
      jased = 0

      ! Run the code under test
      call sets01zbnd(n01=0, jasetBlDepth=0)

      ! Check results
      call f90_expect_near(hs, s0, tolerance, "water depth is not consistent with water level")
      call f90_expect_near(vol1, &
                           [(bottom_area*normalized_layer_thickness*new_water_level, integer :: i=1, number_of_boundary_points * (number_of_layers + 1))], &
                           tolerance, "cell volume is not consistent with water level")
      call f90_expect_near(zws(2), s0(1), tolerance, "top layer interface is not consistent with water level")
      nullify (ice_apply_pressure)

   end subroutine test_layer_height_water_level_consistency
end module test_3d_layer_administration
