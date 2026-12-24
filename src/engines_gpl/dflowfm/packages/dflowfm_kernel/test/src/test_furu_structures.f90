!> Density-driven flow through a drowned gate between two water columns at equal levels.
module test_furu_structures
   use assertions_gtest, only: f90_expect_eq, f90_expect_gt, f90_expect_near
   use precision, only: dp
   use m_furu_structures, only: furu_structures

   implicit none(type, external)

   private

   integer, parameter :: NUM_LAYERS = 3
   integer, parameter :: LEFT_BOTTOM_LAYER = 3
   integer, parameter :: LEFT_MIDDLE_LAYER = 4
   integer, parameter :: LEFT_TOP_LAYER = 5
   integer, parameter :: RIGHT_BOTTOM_LAYER = 7
   integer, parameter :: RIGHT_MIDDLE_LAYER = 8
   integer, parameter :: RIGHT_TOP_LAYER = 9

   real(kind=dp), parameter :: INITIAL_COMPUTATION_TIME_STEP = 100.0_dp
   real(kind=dp), parameter :: TOLERANCE = 1.0e-10_dp
   real(kind=dp), parameter :: AMBIENT_WATER_DENSITY = 1001.0_dp
   real(kind=dp), parameter :: FRESH_WATER_DENSITY = 1000.0_dp
   real(kind=dp), parameter :: SALT_WATER_DENSITY = 1025.0_dp
   real(kind=dp), parameter :: BRACKISH_WATER_DENSITY = (FRESH_WATER_DENSITY + SALT_WATER_DENSITY) / 2.0_dp

   ! Drowned gate with identical layer interfaces on both sides.
   real(kind=dp), parameter :: INITIAL_WATER_LEVEL = 1.0_dp
   real(kind=dp), parameter :: INITIAL_BED_LEVEL = -1.0_dp
   real(kind=dp), parameter :: CREST_LEVEL = 0.0_dp
   real(kind=dp), parameter :: GATE_LOWER_EDGE_LEVEL = 0.25_dp
   real(kind=dp), parameter :: GATE_DOOR_HEIGHT = 2.0_dp
   real(kind=dp), parameter :: CREST_LENGTH = 10.0_dp
   real(kind=dp), parameter :: LINK_WIDTH = 100.0_dp
   real(kind=dp), parameter :: LINK_LENGTH = 1.0_dp
   real(kind=dp), parameter :: CHEZY_COEFFICIENT = 50.0_dp
   real(kind=dp), parameter :: WATER_DEPTH = INITIAL_WATER_LEVEL - INITIAL_BED_LEVEL
   real(kind=dp), parameter :: SALINE_LAYER_FRACTION = 1.0_dp / 8.0_dp
   real(kind=dp), parameter :: SALINE_LAYER_TOP = CREST_LEVEL + SALINE_LAYER_FRACTION * (INITIAL_WATER_LEVEL - CREST_LEVEL)
   real(kind=dp), dimension(NUM_LAYERS + 1), parameter :: LAYER_INTERFACES = &
      [INITIAL_BED_LEVEL, CREST_LEVEL, SALINE_LAYER_TOP, INITIAL_WATER_LEVEL]
   real(kind=dp), parameter :: EQUIVALENT_UNIFORM_DENSITY = FRESH_WATER_DENSITY + &
      SALINE_LAYER_FRACTION * (SALT_WATER_DENSITY - FRESH_WATER_DENSITY)

   ! Separate column for the effective density checks.
   real(kind=dp), dimension(2), parameter :: BED_LEVELS = [-3.0_dp, 0.0_dp]
   real(kind=dp), parameter :: SPECIFIED_CREST_LEVEL = -2.0_dp
   real(kind=dp), parameter :: WATER_SURFACE_LEVEL = 2.0_dp
   real(kind=dp), parameter :: LOW_CREST_LEVEL = -4.0_dp

contains

   !$gtest
   !> A density contrast in the lowest eighth above the crest drives a reversible flow.
   subroutine test_furu_structures__stratified_gate_discharge() bind(C)
      use m_flow, only: au, ru, rho

      real(kind=dp) :: forward

      call setup_two_columns_and_gate()

      rho(LEFT_MIDDLE_LAYER) = SALT_WATER_DENSITY
      forward = discharge()
      call f90_expect_gt(forward, 0.0_dp, "The denser left column should drive positive flow.")
      call f90_expect_near(au(2), 0.0_dp, TOLERANCE, "The layer below the crest must be blocked.")
      call f90_expect_near(sum(au(2:4) * ru(2:4)), forward, TOLERANCE, "Layer discharges must sum to the link discharge.")

      rho(LEFT_MIDDLE_LAYER) = FRESH_WATER_DENSITY
      rho(RIGHT_MIDDLE_LAYER) = SALT_WATER_DENSITY
      call f90_expect_near(discharge(), -forward, TOLERANCE, "Mirroring the profile must reverse the discharge.")

      rho(RIGHT_MIDDLE_LAYER:RIGHT_TOP_LAYER) = EQUIVALENT_UNIFORM_DENSITY
      call f90_expect_near(discharge(), -forward, TOLERANCE, "Equal pressure at the crest must give the same discharge.")
   end subroutine test_furu_structures__stratified_gate_discharge

   !$gtest
   !> A density contrast below the crest cannot drive flow.
   subroutine test_furu_structures__gate_density_below_crest() bind(C)
      use m_flow, only: rho

      call setup_two_columns_and_gate()

      rho(LEFT_BOTTOM_LAYER) = SALT_WATER_DENSITY
      call f90_expect_near(discharge(), 0.0_dp, TOLERANCE, "Salt below the crest cannot drive flow.")
   end subroutine test_furu_structures__gate_density_below_crest

   !$gtest
   subroutine test_furu_structures__gate_density_disabled() bind(C)
      use m_flow, only: rho

      call setup_two_columns_and_gate(use_density=.false.)

      rho(LEFT_BOTTOM_LAYER:LEFT_TOP_LAYER) = SALT_WATER_DENSITY
      call f90_expect_near(discharge(), 0.0_dp, TOLERANCE, "Disabling density must suppress baroclinic flow.")
   end subroutine test_furu_structures__gate_density_disabled

   !$gtest
   !> Vertically uniform profiles must reproduce the depth-averaged gate solution.
   subroutine test_furu_structures__uniform_gate_2d_3d() bind(C)
      use m_flow, only: rho, kmx

      real(kind=dp) :: q3d

      call setup_two_columns_and_gate()

      rho(LEFT_BOTTOM_LAYER:LEFT_TOP_LAYER) = SALT_WATER_DENSITY
      q3d = discharge()
      kmx = 0
      rho(1) = SALT_WATER_DENSITY
      call f90_expect_gt(q3d, 0.0_dp, "The saline column should drive flow towards fresh water.")
      call f90_expect_near(discharge(), q3d, TOLERANCE, "Uniform 3D and 2D discharges must agree.")
   end subroutine test_furu_structures__uniform_gate_2d_3d

   !$gtest
   !> Only the wet part of each layer above the hydraulic crest contributes to pressure.
   subroutine test_furu_structures__effective_structure_density() bind(C)
      use m_flow, only: kbot, ktop, rho, rhomean, s1, zws
      use m_furu_structures, only: compute_effective_structure_density
      use m_general_structure, only: effective_crest_level

      real(kind=dp), dimension(4), target :: densities
      real(kind=dp) :: crest

      kbot = [2]
      ktop = [4]
      zws = [-5.0_dp, -2.0_dp, 0.0_dp, 3.0_dp]
      s1 = [WATER_SURFACE_LEVEL]
      densities = [0.0_dp, SALT_WATER_DENSITY, BRACKISH_WATER_DENSITY, FRESH_WATER_DENSITY]
      rho => densities
      rhomean = AMBIENT_WATER_DENSITY

      crest = effective_crest_level(SPECIFIED_CREST_LEVEL, BED_LEVELS, .false.)
      call f90_expect_near(compute_effective_structure_density(1, crest), FRESH_WATER_DENSITY, TOLERANCE, &
                           "The higher bed leaves only two metres of fresh water.")
      crest = effective_crest_level(SPECIFIED_CREST_LEVEL, BED_LEVELS, .true.)
      call f90_expect_near(compute_effective_structure_density(1, crest), &
                           (BRACKISH_WATER_DENSITY + FRESH_WATER_DENSITY) / 2.0_dp, TOLERANCE, &
                           "The saline layer below the specified crest must not contribute.")
      call f90_expect_near(compute_effective_structure_density(1, WATER_SURFACE_LEVEL), rhomean, TOLERANCE, &
                           "A crest at the water surface must give ambient density.")

      densities = FRESH_WATER_DENSITY
      call f90_expect_near(compute_effective_structure_density(1, LOW_CREST_LEVEL), FRESH_WATER_DENSITY, TOLERANCE, &
                           "A uniform column must retain its 2D density.")
      ktop(1) = kbot(1) - 1
      call f90_expect_near(compute_effective_structure_density(1, LOW_CREST_LEVEL), rhomean, TOLERANCE, &
                           "A column without active layers must give ambient density.")
      nullify (rho)
   end subroutine test_furu_structures__effective_structure_density

   function discharge() result(q)
      use m_flow, only: au, fu, ru
      use unstruc_channel_flow, only: network

      real(kind=dp) :: q

      ! Start each linearisation from rest. Equal water levels eliminate the FU term.
      associate (structure => network%sts%struct(1))
         structure%au = 0.0_dp
         structure%generalst%fu = 0.0_dp
         structure%generalst%ru = 0.0_dp
         structure%generalst%au = 0.0_dp
      end associate
      au = 0.0_dp
      fu = 0.0_dp
      ru = 0.0_dp
      call furu_structures()
      q = au(1) * ru(1)
   end function discharge

   subroutine setup_two_columns_and_gate(use_density)
      use m_1d_structures, only: initialize_structure_links
      use m_alloc, only: realloc
      use m_flow, only: kbot, ktop, lbot, ltop, s1, zws, hu, u1, v, q1, frcu, ifrcutp, rhomean, potential_density, kmx, rho, au, fu, ru
      use m_flowgeom, only: ln, lnx1d, kcu, bl, bob0, wu, dx
      use m_flowparameters, only: jasal, jastructurelayersactive, changeStructureDimensions
      use m_flowtimes, only: dts
      use m_roughness, only: R_CHEZY
      use network_data, only: LINK_2D
      use fm_external_forcings_data, only: ff3
      use unstruc_channel_flow, only: network, ST_GENERAL_ST

      logical, optional, intent(in) :: use_density !< Enable density-driven gate flow (default: true).

      integer :: status

      kmx = NUM_LAYERS
      jasal = 1
      jastructurelayersactive = 1
      changeStructureDimensions = .true.
      dts = INITIAL_COMPUTATION_TIME_STEP
      rhomean = FRESH_WATER_DENSITY
      s1 = [INITIAL_WATER_LEVEL, INITIAL_WATER_LEVEL]
      bl = [INITIAL_BED_LEVEL, INITIAL_BED_LEVEL]
      kbot = [LEFT_BOTTOM_LAYER, RIGHT_BOTTOM_LAYER]
      ktop = [LEFT_TOP_LAYER, RIGHT_TOP_LAYER]
      zws = [0.0_dp, LAYER_INTERFACES, LAYER_INTERFACES]
      call realloc(potential_density, size(zws), fill=rhomean, keepExisting=.false.)
      rho => potential_density

      lnx1d = 0
      kcu = [LINK_2D]
      ln = reshape([1, 2, LEFT_BOTTOM_LAYER, RIGHT_BOTTOM_LAYER, LEFT_MIDDLE_LAYER, RIGHT_MIDDLE_LAYER, &
                    LEFT_TOP_LAYER, RIGHT_TOP_LAYER], [2, NUM_LAYERS + 1])
      lbot = [2]
      ltop = [4]
      bob0 = reshape(bl, [2, 1])
      wu = [LINK_WIDTH]
      dx = [LINK_LENGTH]
      hu = [WATER_DEPTH, LAYER_INTERFACES(2:) - INITIAL_BED_LEVEL]
      frcu = [CHEZY_COEFFICIENT]
      ifrcutp = [R_CHEZY]
      call realloc(au, 4)
      call realloc(fu, 4)
      call realloc(ru, 4)
      call realloc(u1, 4, fill=0.0_dp, keepExisting=.false.)
      call realloc(v, 4, fill=0.0_dp, keepExisting=.false.)
      call realloc(q1, 4, fill=0.0_dp, keepExisting=.false.)
      call realloc(ff3, [3, kmx], lindex=[1, 0], keepExisting=.false.)

      network%sts%count = 1
      network%sts%size = 1
      allocate (network%sts%struct(1))
      associate (structure => network%sts%struct(1))
         structure%id = 'drowned gate'
         structure%type = ST_GENERAL_ST
         allocate (structure%generalst)
         status = initialize_structure_links(structure, 1, [1], wu)
         call f90_expect_eq(status, 0, "Failed to initialize the gate link.")
      end associate
      associate (gate => network%sts%struct(1)%generalst)
         gate%useDensity = .true.
         if (present(use_density)) then
            gate%useDensity = use_density
         end if
         gate%velheight = .true.
         gate%allowedflowdir = 0
         gate%uselimitFlowNeg = .false.
         gate%uselimitFlowPos = .false.
         gate%zu1 = 0.0_dp
         gate%zu2 = 0.0_dp
         gate%zs = CREST_LEVEL
         gate%zd1 = 0.0_dp
         gate%zd2 = 0.0_dp
         gate%wu1 = wu(1)
         gate%wu2 = wu(1)
         gate%ws = wu(1)
         gate%wd1 = wu(1)
         gate%wd2 = wu(1)
         gate%gateLowerEdgeLevel = GATE_LOWER_EDGE_LEVEL
         gate%gateopeningwidth = 0.0_dp
         gate%gatedoorheight = GATE_DOOR_HEIGHT
         gate%crestlength = CREST_LENGTH
         gate%extraresistance = 0.0_dp
         gate%cgf_pos = 1.0_dp
         gate%cgd_pos = 1.0_dp
         gate%cwf_pos = 1.0_dp
         gate%cwd_pos = 1.0_dp
         gate%mugf_pos = 1.0_dp
         gate%cgf_neg = 1.0_dp
         gate%cgd_neg = 1.0_dp
         gate%cwf_neg = 1.0_dp
         gate%cwd_neg = 1.0_dp
         gate%mugf_neg = 1.0_dp
      end associate
   end subroutine setup_two_columns_and_gate
end module test_furu_structures
