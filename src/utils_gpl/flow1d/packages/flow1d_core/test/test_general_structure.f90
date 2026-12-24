module test_general_structure
   use precision, only: dp
   use assertions_gtest
   use m_General_Structure

   implicit none(type, external)

   ! Water density constants to test baroclinic effects
   real(kind=dp), parameter, private :: FRESH_WATER_DENSITY = 1000.0_dp
   real(kind=dp), parameter, private :: SALT_WATER_DENSITY = 1025.0_dp
   real(kind=dp), parameter, private :: CREST_LEVEL = 0.0_dp
   real(kind=dp), parameter, private :: DROWNED_GATE_LOWER_EDGE_LEVEL = CREST_LEVEL + 0.25_dp

contains

   !$gtest
   subroutine test_genstru_1d2d_door_not_in_water() bind(C)
      real(kind=dp) :: q_fully_opened_no_door, q_fully_opened_door_100_percent, q_fully_opened_door_50_percent
      real(kind=dp), parameter :: TOLERANCE = 1.0e-3_dp

      type(t_GeneralStructure), pointer :: general_structure

      allocate(general_structure)
      
      general_structure = create_general_structure()
      
      ! General structure fully opened and door 100 percent opened
      general_structure%gateclosedfractiononlink(1) = 0.0_dp
      general_structure%gateLowerEdgeLevel = 50.0_dp
      general_structure%gateopeningwidth = general_structure%ws
      q_fully_opened_no_door = compute(general_structure)

      ! General structure fully opened and door 100 percent closed
      general_structure%gateclosedfractiononlink(1) = 1.0_dp
      general_structure%gateLowerEdgeLevel = 50.0_dp      
      general_structure%gateopeningwidth = 0.0_dp
      q_fully_opened_door_100_percent = compute(general_structure)
      
      ! General structure fully opened and door 50 percent closed
      general_structure%gateclosedfractiononlink(1) = 0.5_dp
      general_structure%gateLowerEdgeLevel = 50.0_dp      
      general_structure%gateopeningwidth = 50.0_dp
      q_fully_opened_door_50_percent = compute(general_structure)

      call f90_expect_near(q_fully_opened_no_door, q_fully_opened_door_100_percent, TOLERANCE, "The discharge for no door is different from the discharge for a door hanging over the structure.")
      call f90_expect_near(q_fully_opened_door_100_percent, q_fully_opened_door_50_percent, TOLERANCE, "The discharge for no door is different from the discharge for a door partly hanging over the structure.")
      
   end subroutine test_genstru_1d2d_door_not_in_water

   !$gtest
   subroutine test_genstru_1d2d_crestwidth_reduced() bind(C)
      real(kind=dp) :: q_fully_opened_no_door, q_fully_opened_door_100_percent, q_fully_opened_door_50_percent
      real(kind=dp) :: q_w_50m_no_door, q_w100_door_opening_50m
      real(kind=dp), parameter :: TOLERANCE = 1.0e-6_dp

      type(t_GeneralStructure), pointer :: general_structure

      allocate(general_structure)
      
      general_structure = create_general_structure()
      
      ! General structure width 50 m no door
      general_structure%gateclosedfractiononlink(1) = 0.0_dp
      general_structure%gateLowerEdgeLevel = 50.0_dp
      general_structure%ws = 50.0_dp
      general_structure%gateopeningwidth = general_structure%ws
      q_w_50m_no_door = compute(general_structure)

      ! General structure width 100 percent door opening 50 m gate lower edge level == crest level
      general_structure%gateclosedfractiononlink(1) = 0.5_dp
      general_structure%gateLowerEdgeLevel = general_structure%zs
      general_structure%ws = 100.0_dp
      general_structure%gateopeningwidth = 50.0_dp
      q_w100_door_opening_50m = compute(general_structure)

      call f90_expect_near(q_w_50m_no_door, q_w100_door_opening_50m, q_w_50m_no_door * TOLERANCE, &
               "The discharge for no door is different from the discharge for a door obstructing a part of the structure.")
      
   end subroutine test_genstru_1d2d_crestwidth_reduced
 
   !$gtest
   subroutine test_genstru_equal_densities() bind(C)
      type(t_GeneralStructure), pointer :: gate
      real(kind=dp) :: q_fresh, q_salt, fu_fresh, ru_fresh

      gate => create_general_structure(lower_edge_level=DROWNED_GATE_LOWER_EDGE_LEVEL)
      gate%gateopeningwidth = 0.0_dp
      q_fresh = compute(gate, FRESH_WATER_DENSITY, FRESH_WATER_DENSITY, 1.05_dp, 1.0_dp)
      fu_fresh = gate%fu(1, 1)
      ru_fresh = gate%ru(1, 1)
      q_salt = compute(gate, SALT_WATER_DENSITY, SALT_WATER_DENSITY, 1.05_dp, 1.0_dp)

      call f90_expect_gt(q_fresh, 0.0_dp, "The water level difference should drive flow.")
      call f90_expect_near(q_salt, q_fresh, 1.0e-10_dp, "Uniform density should not affect discharge.")
      call f90_expect_near(gate%fu(1, 1), fu_fresh, 1.0e-10_dp, "Uniform density should not affect FU.")
      call f90_expect_near(gate%ru(1, 1), ru_fresh, 1.0e-10_dp, "Uniform density should not affect RU.")
      call dealloc(gate)
   end subroutine test_genstru_equal_densities

   !$gtest
   subroutine test_genstru_density_driven_flow() bind(C)
      type(t_GeneralStructure), pointer :: gate
      real(kind=dp) :: q

      gate => create_general_structure(lower_edge_level=DROWNED_GATE_LOWER_EDGE_LEVEL)
      gate%gateopeningwidth = 0.0_dp
      q = compute(gate, SALT_WATER_DENSITY, FRESH_WATER_DENSITY, 1.0_dp, 1.0_dp)

      call f90_expect_gt(q, 0.0_dp, "At equal water levels, flow should go from salt to fresh water.")
      call dealloc(gate)
   end subroutine test_genstru_density_driven_flow

   !$gtest
   subroutine test_genstru_mirrored_density_flow() bind(C)
      type(t_GeneralStructure), pointer :: gate
      real(kind=dp) :: q_forward, q_reverse

      gate => create_general_structure(lower_edge_level=DROWNED_GATE_LOWER_EDGE_LEVEL)
      gate%gateopeningwidth = 0.0_dp
      ! The density contrast outweighs the opposing 1 cm water level difference.
      q_forward = compute(gate, density_left_side=SALT_WATER_DENSITY, level_left=1.0_dp, level_right=1.01_dp)
      q_reverse = compute(gate, density_right_side=SALT_WATER_DENSITY, level_left=1.01_dp, level_right=1.0_dp)

      call f90_expect_gt(q_forward, 0.0_dp, "The denser side should drive flow against the water level gradient.")
      call f90_expect_near(q_reverse, -q_forward, 1.0e-10_dp, "Mirroring both sides should reverse discharge.")
      call dealloc(gate)
   end subroutine test_genstru_mirrored_density_flow

   !$gtest
   subroutine test_genstru_drowned_gate_density_ratio() bind(C)
      use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
      type(t_GeneralStructure), pointer :: gate
      real(kind=dp) :: q_uniform, q_contrast
      integer, parameter :: DROWNED_GATE = 4

      gate => create_general_structure(lower_edge_level=DROWNED_GATE_LOWER_EDGE_LEVEL)
      gate%gateopeningwidth = 0.0_dp
      q_uniform = compute(gate, FRESH_WATER_DENSITY, FRESH_WATER_DENSITY, 1.05_dp, 1.0_dp)
      call f90_expect_eq(gate%state(1, 1), DROWNED_GATE, "The reference gate should be drowned.")
      q_contrast = compute(gate, SALT_WATER_DENSITY, FRESH_WATER_DENSITY, 1.05_dp, 1.0_dp)

      call f90_expect_eq(gate%state(1, 1), DROWNED_GATE, "The gate should remain drowned.")
      call f90_expect_true(ieee_is_finite(q_contrast), "Drowned gate discharge should be finite.")
      call f90_expect_gt(q_contrast, q_uniform, "Higher upstream density should increase discharge.")
      call dealloc(gate)
   end subroutine test_genstru_drowned_gate_density_ratio

   !$gtest
   subroutine test_genstru_closed_gate_density_contrast() bind(C)
      type(t_GeneralStructure), pointer :: gate
      real(kind=dp) :: q

      gate => create_general_structure(lower_edge_level=CREST_LEVEL)
      gate%gateopeningwidth = 0.0_dp
      q = compute(gate, SALT_WATER_DENSITY, FRESH_WATER_DENSITY, 1.0_dp, 1.0_dp)

      call f90_expect_near(q, 0.0_dp, 1.0e-12_dp, "A density difference cannot drive flow through a closed gate.")
      call dealloc(gate)
   end subroutine test_genstru_closed_gate_density_contrast

   !$gtest
   !> A thin saline layer drives less flow than a fully saline column at equal water levels.
   subroutine test_genstru_diluted_density_contrast() bind(C)
      type(t_GeneralStructure), pointer :: gate
      real(kind=dp) :: q_layered
      real(kind=dp) :: q_uniform
      ! The lowest eighth above the crest is 1024 kg/m3 and the rest is fresh.
      real(kind=dp), parameter :: effective_density = 1003.0_dp

      gate => create_general_structure(lower_edge_level=DROWNED_GATE_LOWER_EDGE_LEVEL)
      gate%gateopeningwidth = 0.0_dp
      q_layered = compute(gate, effective_density, FRESH_WATER_DENSITY, 1.0_dp, 1.0_dp)
      q_uniform = compute(gate, 1024.0_dp, FRESH_WATER_DENSITY, 1.0_dp, 1.0_dp)

      call f90_expect_gt(q_layered, 0.0_dp, "The thin saline layer should drive flow towards fresh water.")
      call f90_expect_gt(q_uniform, q_layered, "Diluting the density contrast should reduce discharge.")
      call dealloc(gate)
   end subroutine test_genstru_diluted_density_contrast

   !$gtest
   !> Scaling both effective column densities preserves the pressure ratio and gate discharge.
   subroutine test_genstru_equivalent_density_ratios() bind(C)
      type(t_GeneralStructure), pointer :: gate
      real(kind=dp) :: q_fresh
      real(kind=dp) :: q_brackish
      real(kind=dp), parameter :: scale = 1.01_dp

      gate => create_general_structure(lower_edge_level=DROWNED_GATE_LOWER_EDGE_LEVEL)
      gate%gateopeningwidth = 0.0_dp
      q_fresh = compute(gate, 1003.0_dp, FRESH_WATER_DENSITY, 1.0_dp, 1.0_dp)
      q_brackish = compute(gate, 1003.0_dp * scale, FRESH_WATER_DENSITY * scale, 1.0_dp, 1.0_dp)

      call f90_expect_gt(q_fresh, 0.0_dp, "The effective density contrast should drive flow.")
      call f90_expect_near(q_brackish, q_fresh, 1.0e-10_dp, "Equal density ratios should give equal discharge.")
      call dealloc(gate)
   end subroutine test_genstru_equivalent_density_ratios

   function compute(general_structure, density_left_side, density_right_side, level_left, level_right) result(q)
      type(t_GeneralStructure), pointer, intent(inout) :: general_structure
      real(kind=dp), optional, intent(in) :: density_left_side
      real(kind=dp), optional, intent(in) :: density_right_side
      real(kind=dp), optional, intent(in) :: level_left
      real(kind=dp), optional, intent(in) :: level_right
      
      real(kind=dp) :: fu
      real(kind=dp) :: ru
      real(kind=dp) :: rho_left
      real(kind=dp) :: rho_right
      real(kind=dp) :: s1_up
      real(kind=dp) :: s1_down
      real(kind=dp) :: maxwidth
      real(kind=dp) :: qtotal
      real(kind=dp) :: Cz
      real(kind=dp) :: dxL
      real(kind=dp) :: dt
      real(kind=dp) :: flow_area_up
      real(kind=dp) :: flow_area_down
      real(kind=dp) :: u
      real(kind=dp) :: q, q_prev, diff
      real(kind=dp) :: structwidth
      real(kind=dp) :: flow_area
      real(kind=dp), dimension(2) :: bob0
      logical :: skip_dimension_checks
      integer :: num_iterations

      fu = 0.0_dp
      ru = 0.0_dp
      rho_left = FRESH_WATER_DENSITY
      rho_right = FRESH_WATER_DENSITY
      if (present(density_left_side)) then
         rho_left = density_left_side
      end if
      if (present(density_right_side)) then
         rho_right = density_right_side
      end if
      s1_up = 1.2_dp
      s1_down = 1.0_dp
      if (present(level_left)) then
         s1_up = level_left
      end if
      if (present(level_right)) then
         s1_down = level_right
      end if
      maxwidth = 200.0_dp
      qtotal = 0.0_dp
      Cz = 50.0_dp
      dxL = 1.0_dp
      dt = 100.0_dp
      bob0 = [-1.0_dp, -1.0_dp]
      skip_dimension_checks = .false.
      
      flow_area_up = (s1_up-bob0(1) * maxwidth)
      flow_area_down = (s1_down-bob0(2) * maxwidth)
      flow_area = 0.0_dp
      q = 0.0_dp
      q_prev = 1.0_dp
      diff = 1.0_dp
      general_structure%fu = 0.0_dp
      general_structure%ru = 0.0_dp
      general_structure%au = 0.0_dp
      general_structure%au_max = 0.0_dp
      general_structure%widthcenteronlink(1) = general_structure%ws
      general_structure%ws_actual = general_structure%ws
      general_structure%zs_actual = general_structure%zs
      general_structure%gateopeningwidth_actual= general_structure%gateopeningwidth

      do num_iterations = 1, 100
         call compute_general_structure( &
            genstr=general_structure,&
            direction = 1, &
            L0 = 1, &
            maxWidth = maxwidth, &
            bob0 = [-10.0_dp, -10.0_dp], &
            fuL = fu, &
            ruL = ru, &
            auL = flow_area, &
            as1 = flow_area_up, &
            as2 = flow_area_down, &
            structwidth = structwidth, &
            s1m1 = s1_up, &
            s1m2 = s1_down, &
            qtotal = q, &
            Cz = cz, &
            dxL = dxl, &
            dt = dt, &
            ignore_bed_levels = skip_dimension_checks, &
            density_left_side = rho_left, &
            density_right_side = rho_right &
         )
         u = ru - fu * (s1_down - s1_up)
         q_prev = q
         q = u * flow_area
         diff = abs(q - q_prev) / max(abs(q), abs(q_prev), 1.0_dp)
         if (diff <= 1.0e-4_dp) then
            return
         end if
      end do
      call f90_expect_true(.false., "General structure discharge did not converge in 100 iterations.")
   end function compute
   
   function create_general_structure(lower_edge_level) result(general_structure)
      real(kind=dp), optional, intent(in) :: lower_edge_level
      type(t_GeneralStructure), pointer :: general_structure

      allocate(general_structure)
      ! Initialize fields as needed
      general_structure%zu1 = 0.0_dp
      general_structure%zu2 = 0.0_dp
      general_structure%zs = CREST_LEVEL
      general_structure%zd1 = 0.0_dp
      general_structure%zd2 = 0.0_dp
      ! general_structure%ws_actual = 
      ! general_structure%zs_actual = 
      general_structure%wu1 = 100.0_dp
      general_structure%wu2 = 100.0_dp
      general_structure%ws = 100.0_dp
      general_structure%wd1 = 100.0_dp
      general_structure%wd2 = 100.0_dp
      general_structure%gateLowerEdgeLevel = 100.0_dp
      if (present(lower_edge_level)) then
         general_structure%gateLowerEdgeLevel = lower_edge_level
      end if
      ! general_structure%gateLowerEdgeLevel_actual = 
      general_structure%cgf_pos = 1.0_dp
      general_structure%cgd_pos = 1.0_dp
      general_structure%cwf_pos = 1.0_dp
      general_structure%cwd_pos = 1.0_dp
      general_structure%mugf_pos = 1.0_dp
      general_structure%cgf_neg = 1.0_dp
      general_structure%cgd_neg = 1.0_dp
      general_structure%cwf_neg = 1.0_dp
      general_structure%cwd_neg = 1.0_dp
      general_structure%mugf_neg = 1.0_dp
      general_structure%extraresistance = 0.0_dp
      general_structure%gatedoorheight = 500.0_dp
      general_structure%gateopeningwidth = 50.0_dp
      ! general_structure%gateopeningwidth_actual = 
      general_structure%crestlength = 10.0_dp
      allocate(general_structure%widthcenteronlink(1))
      allocate(general_structure%gateclosedfractiononlink(1))
      general_structure%gateclosedfractiononlink(1) = 1.0_dp
      allocate(general_structure%fu(3,1))
      allocate(general_structure%ru(3,1))
      allocate(general_structure%au(3,1))
      allocate(general_structure%au_max(1))
      general_structure%numlinks = 1
      general_structure%velheight = .true.
      general_structure%openingDirection = GEN_SYMMETRIC
      allocate(general_structure%sOnCrest(1))
      allocate(general_structure%state(3,1))
      general_structure%allowedflowdir = 0
      general_structure%uselimitFlowNeg = .false.
      general_structure%uselimitFlowPos = .false.
      general_structure%limitFlowNeg = huge(1.0_dp)
      general_structure%limitFlowPos = huge(1.0_dp)

   end function create_general_structure
end module test_general_structure
