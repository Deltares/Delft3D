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
!> One-dimensional momentum advection along 1D channels (jaPure1D > 0).
!!
!! Options 1 and 2 use a Perot-type representative node velocity (setuc1d_perot).
!! Options 3 to 5 use the SOBEK-type link advection of M. Borsboom, "Junction advection"
!! (2017-12-29, SVN 65523): 3 = momentum conserving, 4 = weighted momentum/energy conserving,
!! 5 = energy conserving. setuc1d prepares the node and link data once per time step;
!! advect_pure1d_sobek evaluates the advection term per link.
module m_pure1d_advection

   ! Comparison reference: M. Borsboom, "Junction advection", 2017-12-29,
   ! junctionadvection.tex SVN 65523. Equation numbers below refer to that memo.
   ! The junction scheme discussed there corresponds to jaPure1D >= 3;
   ! the uc1D/u1Du path for options 1 and 2 is a separate FM formulation.

   implicit none

   private

   integer, parameter, public :: NO_PURE1D = 0 !< jaPure1D option: no 1D advection.
   integer, parameter, public :: PURE1D_MOMENTUM_CONSERVING = 3 !< jaPure1D option: momentum conserving SOBEK-type advection.
   integer, parameter, public :: PURE1D_WEIGHTED_MOMENTUM_ENERGY_CONSERVING = 4 !< jaPure1D option: area-ratio weighted mix of momentum and energy conserving advection.
   integer, parameter, public :: PURE1D_ENERGY_CONSERVING = 5 !< jaPure1D option: energy conserving SOBEK-type advection.

   public :: setuc1d
   public :: advect_pure1d_sobek

contains

   !> Set representative node velocities (uc1D) and upwind link velocities (u1Du) for jaPure1D options 1 and 2.
   !! The node velocity is the mean of the discharge-weighted inflow and outflow velocities, signed by the
   !! first connected link. Nodes with non-1D links, and junctions when jaJunction1D == 0, are skipped.
   subroutine setuc1d_perot()
      use m_flow, only: jaJunction1D, uc1D, u1, qa, u1Du, kmx
      use m_flowgeom, only: ndx2D, ndxi, nd, kcu, lnxi, lnx, ln, lnx1d
      use network_data, only: LINK_1D_BOUNDARY
      use precision, only: dp
      implicit none

      integer :: L, LL, La, n, nx, ja1D
      integer :: L1 !< index of first link
      real(kind=dp) :: q_in !< [m3/s] sum of inflowing Q over links of node n
      real(kind=dp) :: q_out !< [m3/s] sum of outflowing Q over links of node n
      real(kind=dp) :: qu_in !< [m4/s2] sum of Q*u over inflowing links of node n
      real(kind=dp) :: qu_out !< [m4/s2] sum of Q*u over outflowing links of node n (u = Q/A)
      real(kind=dp) :: uc !< [m/s] representative velocity magnitude at node n

      if (kmx /= 0 .or. lnx1D == 0) then
         return
      end if

      uc1D = 0.0_dp
      do n = ndx2D + 1, ndxi
         nx = nd(n)%lnx

         ja1D = 1
         do LL = 1, nx
            L = nd(n)%ln(LL)
            La = abs(L)
            if (abs(kcu(La)) /= 1) then
               ja1D = 0
            end if
         end do
         if (ja1D == 0) then
            cycle
         end if
         if (jaJunction1D == 0 .and. nx > 2) then
            cycle
         end if

         qu_in = 0.0_dp
         qu_out = 0.0_dp
         q_in = 0.0_dp
         q_out = 0.0_dp
         do LL = 1, nx ! loop over all links of the upstream node
            L = nd(n)%ln(LL) ! positive if link points to node, negative if links points from node
            La = abs(L)

            if (L * u1(La) >= 0.0_dp) then ! inflowing: positive flow to this node, or negative flow from this node
               qu_in = qu_in + qa(La) * u1(La)
               q_in = q_in + abs(qa(La))
            else ! outflowing: positive flow from this node, or negative flow to this node
               qu_out = qu_out + qa(La) * u1(La)
               q_out = q_out + abs(qa(La))
            end if
         end do

         if (q_in > 0.0_dp .and. q_out > 0.0_dp) then
            uc = 0.5_dp * (qu_in / q_in + qu_out / q_out)
         else ! all inflow, all outflow, or stagnant
            uc = 0.0_dp
         end if

         L1 = abs(nd(n)%ln(1))
         uc1D(n) = sign(uc, u1(L1))
      end do

      do LL = lnxi + 1, lnx ! loop over open boundary links
         if (kcu(LL) == LINK_1D_BOUNDARY) then ! 1D boundary link
            n = Ln(1, LL)

            ! a 1D boundary node has just one link (the boundary link)
            ! so the sign of the node is equal to the sign of the link
            uc1D(n) = u1(LL)
         end if
      end do

      u1Du = 0.0_dp
      do L = 1, lnx
         if (qa(L) > 0 .and. abs(uc1D(ln(1, L))) > 0) then ! set upwind ucxu, ucyu  on links
            u1Du(L) = uc1D(ln(1, L))
         else if (qa(L) < 0 .and. abs(uc1D(ln(2, L))) > 0) then
            u1Du(L) = uc1D(ln(2, L))
         end if
      end do
   end subroutine setuc1d_perot

   !> Prepare the 1D advection data for the current time step.
   !! Does nothing for 3D models, models without 1D links, or jaPure1D == 0. Options 1 and 2 call
   !! setuc1d_perot; options 3 and higher call prepare_1d_advection.
   subroutine setuc1d()
      use m_flow, only: kmx, jaPure1D
      use m_flowgeom, only: lnx1D
      implicit none

      if (kmx /= 0 .or. lnx1D == 0) then
         return
      end if
      if (jaPure1D == NO_PURE1D) then
         return
      end if
      if (jaPure1D == 1 .or. jaPure1D == 2) then
         call setuc1d_perot()
         return
      end if

      call prepare_1d_advection()
   end subroutine setuc1d

   !> Prepare junction fluxes for the SOBEK advection scheme (jaPure1D >= 3).
   !!
   !! Per 1D node, it fills the half-link geometry (au1D, sar1D, wu1D, volu1D), the reconstructed
   !! node-end discharges (q1D), and the junction factors alpha_mom_1D and alpha_ene_1D that scale
   !! the reconstructed velocities of outflowing links to balance momentum and energy fluxes.
   subroutine prepare_1d_advection()
      use m_flow, only: qin, vol0_f, vol1_f, au, &
                        q1D, au1D, sar1D, volu1D, alpha_mom_1D, alpha_ene_1D, lateral_correction, &
                        volume_change
      use m_flowgeom, only: ndx2D, ndxi, nd, dx
      use m_flowparameters, only: eps3
      use m_flowtimes, only: dts, tstart_user, time1
      use precision, only: dp
      implicit none

      integer :: n, nx

      real(kind=dp) :: q_net_1d !< [m3/s] sum of inflowing Q minus sum of outflowing Q over links of node n
      real(kind=dp) :: inflow_momentum_flux !< [m4/s2] sum of Q*u over inflowing links of node n
      real(kind=dp) :: outflow_momentum_flux !< [m4/s2] sum of Q*u over outflowing links of node n (u = Q/A)
      real(kind=dp) :: inflow_energy_flux !< [m5/s3] sum of Q*u**2 over inflowing links of node n
      real(kind=dp) :: outflow_energy_flux !< [m5/s3] sum of Q*u**2 over outflowing links of node n (u = Q/A)

      real(kind=dp) :: surface_area !< [m2] total surface area of node -- equal to a1(n)

      call prepare_lateral_correction(ndx2D, ndxi, nd, qin, volume_change, vol1_f, vol0_f, &
                                      dts, time1, tstart_user, au, dx, eps3, lateral_correction)

      q1D = 0.0_dp
      au1D = 0.0_dp
      sar1D = 0.0_dp
      volu1D = 0.0_dp
      alpha_mom_1D = 0.0_dp
      alpha_ene_1D = 0.0_dp
      do n = ndx2D + 1, ndxi
         nx = nd(n)%lnx

         call prepare_node_link_geometry(n, q_net_1d, surface_area)

         call prepare_node_fluxes(n, q_net_1d, surface_area, inflow_momentum_flux, outflow_momentum_flux, &
                                  inflow_energy_flux, outflow_energy_flux)

         ! Sections 3.5.1-3.5.2 propose a small floor on the incoming flux
         ! balance; here a fixed 1e-20 floor is applied to outgoing sums.
         ! Eqs. (44)-(47): one factor per junction scales the reconstructed
         ! outgoing velocities. Momentum flux is linear in that factor and
         ! energy flux quadratic, hence the square root for alpha_ene_1D.
         alpha_mom_1D(n) = inflow_momentum_flux / max(eps3, outflow_momentum_flux)
         alpha_ene_1D(n) = sqrt(inflow_energy_flux / max(eps3, outflow_energy_flux))
      end do

   end subroutine prepare_1d_advection

   !> Update the half-link geometry data of all links connected to node n: \n
   !! * wu1D, \n
   !! * au1D, \n
   !! * sar1D, \n
   !! * volu1D, \n
   !! * The net discharge, q_net_1d, into the cell is computed as the sum of the discharges of the connected 1D links into the cell.
   !!   In other words, 1D2D links are omitted in the netto discharge calculation, since they contribute to lateral flow rather than the net inflow.
   subroutine prepare_node_link_geometry(n, q_net_1d, surface_area)
      use m_flow, only: qa, s1, wu1D, au1D, sar1D, volu1D
      use m_flowgeom, only: nd, dx, kcu, bl
      use m_get_prof_1D, only: getprof_1D
      use precision, only: dp
      implicit none

      integer, intent(in) :: n !< Node index.
      real(kind=dp), intent(out) :: q_net_1d !< [m3/s] Net discharge into the node.
      real(kind=dp), intent(out) :: surface_area !< [m2] Total surface area of the node, i.e. the sum of the half-link 
                                                 !! surface areas of all connected 1d links. The storage area of storage nodes 
                                                 !! and of 1D2D links is not included.
       
      integer :: L, LL, La, k
      real(kind=dp) :: h, half_link_length, perim
      real(kind=dp) :: total_cs_area, total_width, flow_cs_area, flow_width, link_surface_area

      q_net_1d = 0.0_dp
      surface_area = 0.0_dp
      do LL = 1, nd(n)%lnx
         L = nd(n)%ln(LL) ! positive if link points to node, negative if link points from node
         La = abs(L)
         if (abs(kcu(La)) /= 1) then
            cycle
         end if

         half_link_length = 0.5_dp * dx(La)
         if (L > 0) then
            k = 2
         else
            k = 1
         end if

         h = max(0.0_dp, s1(n) - bl(n))
         call getprof_1D(La, h, total_cs_area, total_width, japerim = 0, calcconv = 0, perim = perim)
         call getprof_1D(La, h, flow_cs_area, flow_width, japerim = 1, calcconv = 0, perim = perim)
         link_surface_area = total_width * half_link_length
         wu1D(k, La) = total_width
         au1D(k, La) = flow_cs_area
         sar1D(k, La) = link_surface_area

         surface_area = surface_area + link_surface_area
         volu1D(La) = volu1D(La) + flow_cs_area * half_link_length
         q_net_1d = q_net_1d + real(sign(1, L), kind=dp) * qa(La)
      end do
   end subroutine prepare_node_link_geometry

   !> Reconstruct the discharges at the node ends of the links connected to node n (q1D), and sum
   !! the incoming and outgoing momentum and energy fluxes at the node.
   !! The net inflow (= q_net_1d, calculated in prepare_node_link_geometry) is distributed over 
   !! the links in proportion to their half-link surface area,
   !! so that the reconstructed discharges satisfy mass conservation at the node (sum of inflows equals sum of outflows).
   subroutine prepare_node_fluxes(n, q_net_1d, surface_area, inflow_momentum_flux, outflow_momentum_flux, &
                                  inflow_energy_flux, outflow_energy_flux)
      use m_flow, only: u1, qa, q1D, au1D, sar1D
      use m_flowgeom, only: nd, kcu
      use precision, only: dp
      implicit none

      integer, intent(in) :: n !< Node index.
      real(kind=dp), intent(in) :: q_net_1d !< [m3/s] Net discharge into the node.
      real(kind=dp), intent(in) :: surface_area !< [m2] Total surface area of the node.
      real(kind=dp), intent(out) :: inflow_momentum_flux !< [m4/s2] Incoming momentum flux.
      real(kind=dp), intent(out) :: outflow_momentum_flux !< [m4/s2] Outgoing momentum flux.
      real(kind=dp), intent(out) :: inflow_energy_flux !< [m5/s3] Incoming energy flux.
      real(kind=dp), intent(out) :: outflow_energy_flux !< [m5/s3] Outgoing energy flux.

      integer :: L, LL, La
      real(kind=dp) :: u, q, flow_cs_area, link_surface_area
      real(kind=dp) :: dzw_dt !< [m/s] Water level change rate.

      inflow_momentum_flux = 0.0_dp
      outflow_momentum_flux = 0.0_dp
      inflow_energy_flux = 0.0_dp
      outflow_energy_flux = 0.0_dp
      if (surface_area > 0) then
         dzw_dt = q_net_1d / surface_area
      else 
         dzw_dt = 0.0_dp
      end if 
      
      do LL = 1, nd(n)%lnx ! loop over all links connected to the node
         L = nd(n)%ln(LL) ! positive if link points to node, negative if links points from node
         La = abs(L)
         if (abs(kcu(La)) /= 1) then
            cycle
         end if

         if (L > 0) then ! link points to node: reduce by the storage on the remainder of the link
            link_surface_area = sar1D(2, La)
            flow_cs_area = au1D(2, La)
            q = qa(La) - link_surface_area * dzw_dt
            q1D(2, La) = q
         else ! link points from node: increase by the storage on the first part of the link
            link_surface_area = sar1D(1, La)
            flow_cs_area = au1D(1, La)
            q = qa(La) + link_surface_area * dzw_dt
            q1D(1, La) = q
         end if

         if ((L * q) >= 0.0_dp) then ! inflowing: positive flow to this node, or negative flow from this node
            u = u1(La)
            if ((q * u) > 0) then ! flow direction at link equal to flow direction at node
               inflow_momentum_flux = inflow_momentum_flux + abs(q * u)
               inflow_energy_flux = inflow_energy_flux + abs(q * u**2)
            else ! flow direction at link opposite to flow direction at node, so use 0 velocity inflow
               ! no contribution if u = 0
            end if
         elseif (flow_cs_area > 0.0_dp) then ! outflowing: negative flow to this node, or positive flow from this node
            u = q / flow_cs_area
            outflow_momentum_flux = outflow_momentum_flux + abs(q * u)
            outflow_energy_flux = outflow_energy_flux + abs(q * u**2)
         end if
      end do
   end subroutine prepare_node_fluxes

   !> Compute the lateral and storage correction per link without modifying global state.
   !! Per 1D node, the variable lateral_flow contains the total discharge that does noet bear
   !! momentum upon inflow and is calculated as the sum of:
   !! 1. the lateral flow (=qin(n))
   !! 2. minus the storage gain 
   !! 3. plus the lateral flows over connected 1D2D links. 
   !!
   !! The resulting lateral flow is then divided over each link's flow volume au*dx to obtain the lateral correction.
   pure subroutine prepare_lateral_correction(ndx2D, ndxi, nd, qin, volume_change, vol1_f, vol0_f, &
                                              dts, time1, tstart_user, au, dx, eps3, lateral_correction)
      use m_flowgeom, only: tnode, kcu
      use m_flow, only: qa
      use precision, only: dp
      implicit none

      integer, intent(in) :: ndx2D !< Number of 2D flow nodes; 1D nodes start at ndx2D + 1.
      integer, intent(in) :: ndxi !< Number of internal flow nodes.
      type(tnode), dimension(:), intent(in) :: nd !< Flow node administration.
      real(kind=dp), dimension(:), intent(in) :: qin !< [m3/s] Lateral inflow per node.
      real(kind=dp), dimension(:), intent(in) :: volume_change !< [m3] Total volume change per node during the last time step.
      real(kind=dp), dimension(:), intent(in) :: vol1_f !< [m3] Flow volume per node at the end of the time step.
      real(kind=dp), dimension(:), intent(in) :: vol0_f !< [m3] Flow volume per node at the start of the time step.
      real(kind=dp), intent(in) :: dts !< [s] Time step.
      real(kind=dp), intent(in) :: time1 !< [s] Current time.
      real(kind=dp), intent(in) :: tstart_user !< [s] Start time of the simulation.
      real(kind=dp), dimension(:), intent(in) :: au !< [m2] Flow area per link.
      real(kind=dp), dimension(:), intent(in) :: dx !< [m] Link length.
      real(kind=dp), intent(in) :: eps3 !< [m2] Minimum flow area for a link to receive a correction.
      real(kind=dp), dimension(:), intent(out) :: lateral_correction !< [1/s] Lateral and storage correction per link.

      integer :: L, LL, La, n, nx, n_1d_links
      real(kind=dp) :: lateral_flow !< [m3/s] lateral flow into the node

      lateral_correction = 0.0_dp
      if (time1 > tstart_user) then
         ! At the first time step, no lateral correction is applied.
         lateral_flow = 0.0_dp
         do n = ndx2D + 1, ndxi
            nx = nd(n)%lnx
            ! Lateral discharge into the node
            lateral_flow = qin(n)
            ! change in storage volume storage volume = (vol1(n) - vol1_f(n))
            ! a positive change in storage volume means that the node is storing water, so the lateral flow into the node is reduced.
            ! volume_change is the total volume of a cell. And is calculated in flow_f0isf1.
            ! vol1_f and vol0_f are flow volumes in a cell and these are up to date at the current time step.
            lateral_flow = lateral_flow - ((volume_change(n) - vol1_f(n) + vol0_f(n))) / dts
            n_1d_links = 0
            do LL = 1, nx ! loop over all links of the upstream node
               L = nd(n)%ln(LL) ! positive if link points to node, negative if links points from node
               La = abs(L)
               if (abs(kcu(La)) == 1) then
                  n_1d_links = n_1d_links + 1
               else
                  lateral_flow = lateral_flow + real(sign(1, L), kind=dp) * qa(La)
               end if
            end do
            if (n_1d_links == 0) then
               cycle
            end if
            do LL = 1, nx ! loop over all links of the upstream node
               L = nd(n)%ln(LL) ! positive if link points to node, negative if links points from node
               La = abs(L)
               if (au(La) > eps3 .and. abs(kcu(La)) == 1) then
                  lateral_correction(La) = lateral_correction(La) + lateral_flow / (real(n_1d_links, kind=dp) * au(La) * dx(La))
               end if

            end do
         end do
      end if

   end subroutine prepare_lateral_correction

   !> Compute the SOBEK-type 1D advection term for one link (jaPure1D >= 3).
   !! Only the upstream link end contributes. The momentum part transports the reconstructed upwind
   !! velocity with Q/Au; the energy part is ((u^U)**2 - u**2)/(2 dx), cf. eq. (27) of the junction
   !! advection memo. The weight am selects momentum (1), energy (0), or the area-ratio mix.
   pure subroutine advect_pure1d_sobek(jaPure1D, u1, au1d1, au1d2, q1d1, q1d2, volu1d, dx, alpha_mom1, alpha_ene1, &
                                       alpha_mom2, alpha_ene2, lateral_correction, advi, advel)
      use precision, only: dp
      implicit none

      integer, intent(in) :: jaPure1D !< 1D advection option: 3 = momentum, 4 = weighted, 5 = energy conserving.
      real(kind=dp), intent(in) :: u1 !< [m/s] Link velocity.
      real(kind=dp), intent(in) :: au1d1 !< [m2] Flow area at the start of the link.
      real(kind=dp), intent(in) :: au1d2 !< [m2] Flow area at the end of the link.
      real(kind=dp), intent(in) :: q1d1 !< [m3/s] Reconstructed discharge at the start of the link.
      real(kind=dp), intent(in) :: q1d2 !< [m3/s] Reconstructed discharge at the end of the link.
      real(kind=dp), intent(in) :: volu1d !< [m3] Flow volume of the link.
      real(kind=dp), intent(in) :: dx !< [m] Link length.
      real(kind=dp), intent(in) :: alpha_mom1 !< [-] Momentum junction factor at the start node.
      real(kind=dp), intent(in) :: alpha_ene1 !< [-] Energy junction factor at the start node.
      real(kind=dp), intent(in) :: alpha_mom2 !< [-] Momentum junction factor at the end node.
      real(kind=dp), intent(in) :: alpha_ene2 !< [-] Energy junction factor at the end node.
      real(kind=dp), intent(in) :: lateral_correction !< [1/s] Lateral and storage correction of the link.
      real(kind=dp), intent(inout) :: advi !< [1/s] Implicit advection coefficient; the positive part of lateral_correction is added.
      real(kind=dp), intent(inout) :: advel !< [m/s2] Explicit advection term; overwritten.

      real(kind=dp) :: am
      real(kind=dp) :: qv
      real(kind=dp) :: u_ene
      real(kind=dp) :: u_mom

      advel = 0.0_dp
      ! The weighted option uses a 1e-4 lower bound on the area-ratio denominator.
      select case (jaPure1D)
      case (PURE1D_MOMENTUM_CONSERVING) ! momentum conserving
         am = 1.0_dp
      case (PURE1D_WEIGHTED_MOMENTUM_ENERGY_CONSERVING) ! weighted
         am = min(au1d1, au1d2) / max(1.0e-4_dp, au1d1, au1d2)
      case (PURE1D_ENERGY_CONSERVING) ! energy conserving
         am = 0.0_dp
      case default
         am = 1.0_dp
      end select

      ! Eq. (16) mixes Q/V and averaged velocity/dx as transport rates.
      ! Here both parts use Q/max(1e-5,volu1d), mixing reconstructed velocities
      ! instead. Eqs. (20) and (22) print Q/V for those velocities; Q/A is used
      ! here, consistent with velocity units and the memo's "flow speed" text.
      ! The same formulation is applied at both link ends.
      u_mom = 0.0_dp
      u_ene = 0.0_dp
      if (q1d1 > 0.0_dp .and. au1d1 > 0.0_dp) then
         qv = q1d1 / max(1.0e-5_dp, volu1d)
         u_mom = alpha_mom1 * q1d1 / au1d1
         u_ene = alpha_ene1 * q1d1 / au1d1
         advel = advel - am * (u_mom - u1) * qv - (1.0_dp - am) * (u_ene**2 - u1**2) / (2.0_dp * dx)
      end if

      if (q1d2 < 0.0_dp .and. au1d2 > 0.0_dp) then
         qv = q1d2 / max(1.0e-5_dp, volu1d)
         u_mom = alpha_mom2 * q1d2 / au1d2
         u_ene = alpha_ene2 * q1d2 / au1d2
         advel = advel + am * (u_mom - u1) * qv + (1.0_dp - am) * (u_ene**2 - u1**2) / (2.0_dp * dx)
      end if

      advi = advi + max(0.0_dp, lateral_correction)
   end subroutine advect_pure1d_sobek

end module m_pure1d_advection
