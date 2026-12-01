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

module m_pillar_update

   implicit none

contains

   ! =================================================================================================
   ! =================================================================================================
   !< Updates the pillar advection term for each link or node depending on the chosen pillar method.
   subroutine pillar_update()
      use precision, only: dp
      use fm_external_forcings_data, only: Cpil
      use m_flowgeom, only: lnx, ln, dx, ndx, xu, yu  !wcx1, wcx2, wcy1, wcy2, 
      use m_flow, only: u1, v, advi, kmx, hu
      use m_pillar, only: pillar_type, PILLAR_DELFT3D_FLOWNODE, PILLAR_DELFT3D_FLOWLINK, PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK
      use m_get_Lbot_Ltop, only: getLbotLtop
      use m_flowtimes, only: time1

      integer :: L !< Link counter
      integer :: k !< Node counter
      integer :: k1 !< First neighbouring node to link
      integer :: k2 !< Second neighbouring node to link
      integer :: LL !< Loop counter for vertical layers within a link
      integer :: Lb !< Bottom layer index of the link
      integer :: Lt !< Top layer index of the link
      real(kind=dp) :: CpilL !> Pillar drag factor as 0.5 * Cd * D * velocity_squared_correction_per_width
      real(kind=dp) :: Fxtot, Fytot  !> Total force components from pillars
      real(kind=dp) :: Fn, Ft !> Force components from pillars at link 
      real(kind=dp), dimension(lnx) :: Fx !> Force components from pillars at links
      real(kind=dp), dimension(lnx) :: Fy !> Force components from pillars at links
      Fx = 0.0_dp
      Fy = 0.0_dp
      Fxtot = 0.0_dp
      Fytot = 0.0_dp

      if (kmx == 0) then
         select case (pillar_type)
         case (PILLAR_DELFT3D_FLOWNODE)
            do L = 1, lnx
               k1 = ln(1, L)
               k2 = ln(2, L)
               CpilL = (Cpil(k1) + Cpil(k2)) * 0.5_dp
               if (CpilL == 0.0_dp) then
                  cycle
               end if
               advi(L) = advi(L) + compute_pillar_advection_term(u1(L), v(L), dx(L), CpilL)
            end do
         case (PILLAR_DELFT3D_FLOWLINK)
            do L = 1, lnx
               if (Cpil(L) == 0.0_dp) then
                  cycle
               end if
               CpilL = Cpil(L)
               advi(L) = advi(L) + compute_pillar_advection_term(u1(L), v(L), dx(L), CpilL)
            end do
         case (PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK)
            do L = 1, lnx
               if (Cpil(L) == 0.0_dp) then
                  cycle
               end if
               advi(L) = advi(L) + compute_pillar_advection_term(u1(L), v(L), dx(L), Cpil(L))
            end do
            if (time1 >= 3599) then
               do L = 1, lnx
                  call compute_total_force_from_pillars(L, u1(L), v(L), Cpil(L), hu(L), Fx(L), Fy(L))
                  Fxtot = Fxtot + Fx(L)
                  Fytot = Fytot + Fy(L)
               end do
               do L = 1, lnx
                  write(*, '(I0, F6.2, F6.2, F12.6, F12.6)') L, xu(L), yu(L), Fx(L), Fy(L) ! To do wo: remove
               end do
               write(*,*) 'Total Force from pillars: Fx =', Fxtot, 'Fy =', Fytot ! To do wo: remove
            end if
         end select
      else
         select case (pillar_type)
         case (PILLAR_DELFT3D_FLOWNODE)
            do L = 1, lnx
               k1 = ln(1, L)
               k2 = ln(2, L)
               CpilL = (Cpil(k1) + Cpil(k2)) * 0.5_dp
               if (CpilL == 0.0_dp) then
                  cycle
               end if
               call getLbotLtop(L, Lb, Lt)
               do LL = Lb, Lt
                  advi(LL) = advi(LL) + compute_pillar_advection_term(u1(LL), v(LL), dx(L), CpilL)
               end do
            end do
         case (PILLAR_DELFT3D_FLOWLINK)
            do L = 1, lnx
               call getLbotLtop(L, Lb, Lt)
               if (Cpil(L) == 0.0_dp) then
                  cycle
               end if
               CpilL = Cpil(L)
               do LL = Lb, Lt
                  advi(LL) = advi(LL) + compute_pillar_advection_term(u1(LL), v(LL), dx(L), CpilL)
               end do
            end do
         case (PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK)
            do L = 1, lnx
               call getLbotLtop(L, Lb, Lt)
               if (Cpil(L) == 0.0_dp) then
                  cycle
               end if
               CpilL = Cpil(L)
               do LL = Lb, Lt
                  advi(LL) = advi(LL) + compute_pillar_advection_term(u1(LL), v(LL), dx(L), CpilL)
               end do
            end do
         end select
      end if

   end subroutine pillar_update

   !> Compute the advection term due to pillar drag in the horizontal plane
   pure function compute_pillar_advection_term(uL, vL, dxL, CpilL) result(advi_Cpil)
      use precision, only: dp

      real(kind=dp), intent(in) :: uL !> Velocity component in the x-direction
      real(kind=dp), intent(in) :: vL !> Velocity component in the y-direction
      real(kind=dp), intent(in) :: dxL !> Grid spacing in the x-direction
      real(kind=dp), intent(in) :: CpilL !> Pillar drag factor as 0.5 * Cd * D * velocity_squared_correction_per_width
      real(kind=dp) :: advi_Cpil !> Advection term due to pillar drag
      real(kind=dp) :: uv !> Magnitude of the velocity vector in the horizontal plane

      uv = sqrt(uL * uL + vL * vL)
      advi_Cpil = CpilL * uv / dxL

   end function compute_pillar_advection_term

   subroutine compute_total_force_from_pillars(L, uL, vL, CpilL, huL, Fx, Fy)
      use precision, only: dp
      use m_flowgeom, only: csu, snu
      
      integer, intent(in) :: L !> Link index
      real(kind=dp), intent(in) :: uL !> Velocity component in the x-direction
      real(kind=dp), intent(in) :: vL !> Velocity component in the y-direction
      real(kind=dp), intent(in) :: CpilL !> Pillar drag factor as 0.5 * Cd * D * velocity_squared_correction_per_width
      real(kind=dp), intent(in) :: huL !> Water depth at link
      real(kind=dp), intent(out) :: Fx !> Normal component of the force
      real(kind=dp), intent(out) :: Fy !> Tangential component of the force

      Fx = - CpilL * uL * sqrt(uL * uL + vL * vL) * csu(L) * huL
      Fy = - CpilL * uL * sqrt(uL * uL + vL * vL) * snu(L) * huL

   end subroutine compute_total_force_from_pillars

end module m_pillar_update
