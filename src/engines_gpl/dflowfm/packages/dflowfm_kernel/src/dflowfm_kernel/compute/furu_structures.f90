!----- AGPL --------------------------------------------------------------------
!
!  Copyright (C)  Stichting Deltares, 2017-2026.
!
!  This file is part of Delft3D (D-Flow Flexible Mesh component).
!
!  Delft3D is free software: you can redistribute it and/or modify
!  it under the terms of the GNU Affero General Public License as
!  published by the Free Software Foundation version 3.
!
!  Delft3D  is distributed in the hope that it will be useful,
!  but WITHOUT ANY WARRANTY; without even the implied warranty of
!  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!  GNU Affero General Public License for more details.
!
!  You should have received a copy of the GNU Affero General Public License
!  along with Delft3D.  If not, see <http://www.gnu.org/licenses/>.
!
!  contact: delft3d.support@deltares.nl
!  Stichting Deltares
!  P.O. Box 177
!  2600 MH Delft, The Netherlands
!
!  All indications and logos of, and references to, "Delft3D",
!  "D-Flow Flexible Mesh" and "Deltares" are registered trademarks of Stichting
!  Deltares, and remain the property of Stichting Deltares. All rights reserved.
!
!-------------------------------------------------------------------------------

!
!

module m_furu_structures

   implicit none

contains

   !> Compute the equivalent uniform density for the hydrostatic pressure at the crest.
   pure function compute_effective_structure_density(node, crest_level) result(density)
      use precision, only: dp
      use m_flow, only: kbot, ktop, rho, rhomean, s1, zws

      integer, intent(in) :: node !< Horizontal flow node on one side of the structure.
      real(kind=dp), intent(in) :: crest_level !< [m] Effective crest level.
      real(kind=dp) :: density !< [kg/m3] Mean density above the crest, or ambient density if dry.
      integer :: k
      real(kind=dp) :: thickness
      real(kind=dp) :: depth
      real(kind=dp) :: mass_per_area

      depth = 0.0_dp
      mass_per_area = 0.0_dp
      do k = kbot(node), ktop(node)
         thickness = min(zws(k), s1(node)) - max(zws(k - 1), crest_level)
         if (thickness > 0.0_dp) then
            depth = depth + thickness
            mass_per_area = mass_per_area + rho(k) * thickness
         end if
      end do

      if (depth > 0.0_dp) then
         density = mass_per_area / depth
      else
         density = rhomean
      end if
   end function compute_effective_structure_density

   subroutine furu_structures()
      use precision, only: dp
      use m_flow, only: changestructuredimensions, hu, epshu, s1, frcu, u1, v, ifrcutp, au, fu, ru, q1, kmx, u0, use_density, rho, rhomean
      use m_flowgeom, only: lnx1d, wu, ln, kcu, bob0, bl, dx, teta
      use m_flowtimes, only: dts
      use m_general_structure, only: update_widths, compute_general_structure, effective_crest_level
      use m_1d_structures, only: set_fu_ru_structure, check_for_changes_on_structures, t_structure
      use m_compound, only: computecompound, t_compound
      use m_Universal_Weir, only: computeuniversalweir
      use m_culvert, only: computeculvert
      use m_bridge, only: computebridge
      use m_oned_functions, only: computepump_all_links
      use unstruc_channel_flow, only: network, st_pump, st_general_st, st_weir, st_gate, st_orifice, getcsparsflow, st_dambreak, &
                                      st_culvert, st_uni_weir, st_bridge, st_longculvert, msgbuf, err_flush, level_warn
      use m_get_chezy, only: get_chezy
      use m_distribute_linearized_3d_structure_coefficients, only: distribute_linearized_3d_structure_coefficients
      use network_data, only: LINK_1D

      implicit none

      integer :: direction
      integer :: istru
      integer :: i
      integer :: k1
      integer :: k2
      integer :: L
      integer :: L0
      integer :: mdown
      integer :: nstrucsg
      integer :: ncompound

      real(kind=dp) :: as1
      real(kind=dp) :: as2
      real(kind=dp) :: Cz
      real(kind=dp) :: dpt
      real(kind=dp) :: maxwidth1
      real(kind=dp) :: maxwidth2
      real(kind=dp) :: perimeter
      real(kind=dp) :: wetdown
      real(kind=dp) :: width
      real(kind=dp) :: density_left_side
      real(kind=dp) :: density_right_side
      real(kind=dp) :: crest_level

      logical :: firstiter
      logical :: SkipDimensionChecks

      type(t_structure), pointer :: pstru
      type(t_compound), pointer :: pcompound

      nstrucsg = network%sts%count
      do istru = 1, nstrucsg
         pstru => network%sts%struct(istru)
         if (pstru%type == ST_PUMP) then
            call computePump_all_links(pstru)
         else
            if (network%sts%struct(istru)%type == ST_GENERAL_ST) then
               SkipDimensionChecks = .not. changeStructureDimensions
               if (pstru%numlinks == 1) then
                  L = abs(pstru%linknumbers(1))
                  if (L <= lnx1D) then
                     if (network%adm%line2cross(L, 2)%c1 < 0) then
                        SkipDimensionChecks = .true.
                     end if
                  end if
               end if
               call update_widths(pstru%generalst, pstru%numlinks, pstru%linknumbers, wu, SkipDimensionChecks)
            end if

            do L0 = 1, pstru%numlinks
               L = abs(pstru%linknumbers(L0))
               direction = sign(1, pstru%linknumbers(L0))
               if (hu(l) > 0) then
                  k1 = ln(1, L)
                  k2 = ln(2, L)

                  select case (network%sts%struct(istru)%type)
                  case (ST_GENERAL_ST)
                     if (.not. pstru%generalst%useDensity .or. .not. use_density()) then
                        density_left_side = rhomean
                        density_right_side = rhomean
                     else if (kmx == 0) then
                        density_left_side = rho(k1)
                        density_right_side = rho(k2)
                     else
                        crest_level = effective_crest_level(pstru%generalst%zs, bob0(:, L), SkipDimensionChecks)
                        density_left_side = compute_effective_structure_density(k1, crest_level)
                        density_right_side = compute_effective_structure_density(k2, crest_level)
                     end if

                     firstiter = .true.
                     ! The upstream flow area is necessary for computing the upstream velocity height
                     ! For 1d the flow area is computed, using the upstream water depth
                     ! For 2D the flow area is computed, using the flow width WU and the waterdepth at the upstream grid cell
                     if (kcu(L) == LINK_1D) then
                        dpt = max(epshu, s1(k1) - bob0(1, L))
                        call GetCSParsFlow(network%adm%line2cross(L, 2), network%crs%cross, dpt, as1, perimeter, width, maxFlowWidth=maxwidth1)
                        dpt = max(epshu, s1(k2) - bob0(2, L))
                        call GetCSParsFlow(network%adm%line2cross(L, 2), network%crs%cross, dpt, as2, perimeter, width, maxFlowWidth=maxwidth2)
                        width = max(maxwidth1, maxwidth2)
                        wu(L) = width
                     else
                        as1 = (s1(k1) - bl(k1)) * wu(L)
                        as2 = (s1(k2) - bl(k2)) * wu(L)
                        width = wu(L)
                     end if
                     Cz = get_chezy(hu(L), frcu(L), u1(L), v(L), ifrcutp(L))
                     au(L) = pstru%au(L0)
                     call compute_general_structure(pstru%generalst, direction, L0, width, bob0(:, L), fu(L), ru(L), &
                                                  au(L), as1, as2, width, s1(k1), s1(k2), q1(L), Cz, dx(L), dts, SkipDimensionChecks, &
                                                  density_left_side, density_right_side)
                     
                  case (ST_DAMBREAK)
                     continue
                  case (ST_CULVERT)
                     if (s1(k1) > s1(k2)) then
                        mdown = k2
                        dpt = s1(k2) - bob0(2, L)
                     else
                        mdown = k1
                        dpt = s1(k1) - bob0(1, L)
                     end if

                     call GetCSParsFlow(network%adm%line2cross(L, 2), network%crs%cross, dpt, wetdown, perimeter, width)

                     wetdown = max(wetdown, 0.0001_dp)
                     call computeculvert(pstru%culvert, pstru%fu(L0), pstru%ru(L0), pstru%au(L0), width, s1(k1), s1(k2), &
                                         pstru%u1(L0), dx(L), dts, wetdown)

                     fu(L) = pstru%fu(L0)
                     ru(L) = pstru%ru(L0)
                     au(L) = pstru%au(L0)
                     continue
                  case (ST_UNI_WEIR)
                     fu(L) = pstru%fu(L0)
                     ru(L) = pstru%ru(L0)
                     au(L) = pstru%au(L0)
                     call computeUniversalWeir(pstru%uniweir, fu(L), ru(L), au(L), width, bob0(:, L), s1(k1), s1(k2), &
                                               q1(L), pstru%u1(L0), dx(L), dts, changeStructureDimensions)
                  case (ST_BRIDGE)
                     dpt = max(epshu, s1(k1) - bob0(1, L))
                     call GetCSParsFlow(network%adm%line2cross(L, 2), network%crs%cross, dpt, as1, perimeter, width)
                     wu(L) = as1 / dpt
                     dpt = max(epshu, s1(k2) - bob0(2, L))
                     call GetCSParsFlow(network%adm%line2cross(L, 2), network%crs%cross, dpt, as2, perimeter, width)
                     ! WU(L) is the average width at the bridge (max of up/downstream side).
                     wu(L) = max(wu(L), as2 / dpt)
                     width = wu(L)
                     call ComputeBridge(pstru%bridge, fu(L), ru(L), au(L), width, s1(k1), s1(k2), pstru%u1(L0), dx(L), dts, &
                                        as1, as2, bob0(:, L), changeStructureDimensions)
                  case (ST_LONGCULVERT)
                     ! NOTE: UNST-4328: long culverts are no actual structures, but rather just normal 1D flow links, no furu-step needed here.
                     continue
                  case default
                     write (msgbuf, '(''Unsupported structure type'', i5)') network%sts%struct(istru)%type
                     call err_flush()
                  end select

                  ! store computed fu, ru and au in structure object. In case this structure
                  ! is a part of a compound structure this data will be used in computeCompound
               else
                  fu(L) = 0.0_dp
                  ru(L) = 0.0_dp
                  au(L) = 0.0_dp
                  if (pstru%type == ST_GENERAL_ST) then
                     pstru%generalst%fu(:, L0) = 0.0_dp
                     pstru%generalst%ru(:, L0) = 0.0_dp
                     pstru%generalst%au(:, L0) = 0.0_dp
                     pstru%generalst%au_max(L0) = 0.0_dp
                     pstru%generalst%state(:, L0) = 0
                  else if (pstru%type == ST_CULVERT) then
                     pstru%culvert%state = 0
                  end if
               end if
               call set_fu_ru_structure(pstru, L0, fu(L), ru(L), au(L))
               call check_for_changes_on_structures(LEVEL_WARN, pstru, bob0(:, L))
            end do
            if (kmx > 0 .and. (pstru%type == ST_GENERAL_ST .or. pstru%type == ST_WEIR .or. &
                               pstru%type == ST_ORIFICE    .or. pstru%type == ST_GATE  )) then
               call distribute_linearized_3d_structure_coefficients(pstru)
            end if
         end if

      end do

      ! Compute FU, RA and AU for compound structures
      ncompound = network%cmps%Count
      do i = 1, ncompound
         pcompound => network%cmps%compound(i)
         do L0 = 1, pcompound%numlinks
            L = abs(pcompound%linknumbers(L0))
            if (hu(l) > 0) then
               call computeCompound(pcompound, network%sts%struct, L0, u0(L), teta(L), fu(L), ru(L), au(L))
            end if
         end do
      end do

   end subroutine furu_structures

end module m_furu_structures
