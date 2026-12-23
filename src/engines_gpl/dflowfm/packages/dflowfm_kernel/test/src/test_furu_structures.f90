!> Density-driven flow through a drowned gate between two water columns at equal levels.
module test_baroclinic_structure
   use assertions_gtest, only: f90_expect_eq, f90_expect_gt, f90_expect_near
   use precision, only: dp
   use m_furu_structures, only: furu_structures

   implicit none(type, external)

   private
   
   real(kind=dp), parameter :: TOLERANCE = 1.0e-10_dp

contains

   !$gtest
   !> A density contrast in the lowest eighth above the crest drives a reversible flow.
   subroutine test_furu_structures__stratified_gate_discharge() bind(C)
      use m_flow, only: au, ru, rho

      real(kind=dp) :: forward

      call setup_gate()
      rho(4) = 1024.0_dp
      forward = discharge()
      call f90_expect_gt(forward, 0.0_dp, "The denser left column should drive positive flow.")
      call f90_expect_near(au(2), 0.0_dp, TOLERANCE, "The layer below the crest must be blocked.")
      call f90_expect_near(sum(au(2:4) * ru(2:4)), forward, TOLERANCE, "Layer discharges must sum to the link discharge.")

      rho(4) = 1000.0_dp
      rho(8) = 1024.0_dp
      call f90_expect_near(discharge(), -forward, TOLERANCE, "Mirroring the profile must reverse the discharge.")

      rho(8:9) = 1003.0_dp
      call f90_expect_near(discharge(), -forward, TOLERANCE, "Equal pressure at the crest must give the same discharge.")
   end subroutine test_furu_structures__stratified_gate_discharge

   !$gtest
   !> A density contrast must be above the crest and explicitly enabled to drive flow.
   subroutine test_furu_structures__gate_density_below_crest() bind(C)
      use m_flow, only: rho
      use unstruc_channel_flow, only: network

      call setup_gate()
      rho(3) = 1025.0_dp
      call f90_expect_near(discharge(), 0.0_dp, TOLERANCE, "Salt below the crest cannot drive flow.")
      rho(4:5) = 1025.0_dp
      network%sts%struct(1)%generalst%useDensity = .false.
      call f90_expect_near(discharge(), 0.0_dp, TOLERANCE, "Disabling density must suppress baroclinic flow.")
   end subroutine test_furu_structures__gate_density_below_crest

   !$gtest
   !> Vertically uniform profiles must reproduce the depth-averaged gate solution.
   subroutine test_furu_structures__uniform_gate_2d_3d() bind(C)
      use m_flow, only: rho, kmx

      real(kind=dp) :: q3d

      call setup_gate()
      rho(3:5) = 1025.0_dp
      q3d = discharge()
      kmx = 0
      rho(1) = 1025.0_dp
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
      real(kind=dp), parameter, dimension(2) :: BED_LEVELS = [-3.0_dp, -1.0_dp]
      real(kind=dp) :: crest

      kbot = [2]
      ktop = [4]
      zws = [-5.0_dp, -2.0_dp, 0.0_dp, 3.0_dp]
      s1 = [2.0_dp]
      densities = [0.0_dp, 1025.0_dp, 1015.0_dp, 1000.0_dp]
      rho => densities
      rhomean = 1001.0_dp

      crest = effective_crest_level(-2.0_dp, BED_LEVELS, .false.)
      call f90_expect_near(compute_effective_structure_density(1, crest), 1005.0_dp, TOLERANCE, &
                           "The higher bed leaves one metre of brackish and two metres of fresh water.")
      crest = effective_crest_level(-2.0_dp, BED_LEVELS, .true.)
      call f90_expect_near(compute_effective_structure_density(1, crest), 1007.5_dp, TOLERANCE, &
                           "The saline layer below the specified crest must not contribute.")
      call f90_expect_near(compute_effective_structure_density(1, 2.0_dp), rhomean, TOLERANCE, &
                           "A crest at the water surface must give ambient density.")

      densities = 1020.0_dp
      call f90_expect_near(compute_effective_structure_density(1, -4.0_dp), 1020.0_dp, TOLERANCE, &
                           "A uniform column must retain its 2D density.")
      ktop(1) = kbot(1) - 1
      call f90_expect_near(compute_effective_structure_density(1, -4.0_dp), rhomean, TOLERANCE, &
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

   subroutine setup_gate()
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

      integer :: status

      kmx = 3
      jasal = 1
      jastructurelayersactive = 1
      changeStructureDimensions = .true.
      dts = 100.0_dp
      rhomean = 1000.0_dp
      s1 = [1.0_dp, 1.0_dp]
      bl = [-1.0_dp, -1.0_dp]
      kbot = [3, 7]
      ktop = [5, 9]
      zws = [0.0_dp, -1.0_dp, 0.0_dp, 0.125_dp, 1.0_dp, -1.0_dp, 0.0_dp, 0.125_dp, 1.0_dp]
      call realloc(potential_density, 9, fill=rhomean, keepExisting=.false.)
      rho => potential_density

      lnx1d = 0
      kcu = [LINK_2D]
      ln = reshape([1, 2, 3, 7, 4, 8, 5, 9], [2, 4])
      lbot = [2]
      ltop = [4]
      bob0 = reshape(bl, [2, 1])
      wu = [100.0_dp]
      dx = [1.0_dp]
      hu = [2.0_dp, 1.0_dp, 1.125_dp, 2.0_dp]
      frcu = [50.0_dp]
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
         gate%velheight = .true.
         gate%allowedflowdir = 0
         gate%uselimitFlowNeg = .false.
         gate%uselimitFlowPos = .false.
         gate%zu1 = 0.0_dp
         gate%zu2 = 0.0_dp
         gate%zs = 0.0_dp
         gate%zd1 = 0.0_dp
         gate%zd2 = 0.0_dp
         gate%wu1 = wu(1)
         gate%wu2 = wu(1)
         gate%ws = wu(1)
         gate%wd1 = wu(1)
         gate%wd2 = wu(1)
         gate%gateLowerEdgeLevel = 0.25_dp
         gate%gateopeningwidth = 0.0_dp
         gate%gatedoorheight = 2.0_dp
         gate%crestlength = 10.0_dp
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
   end subroutine setup_gate
end module test_baroclinic_structure
