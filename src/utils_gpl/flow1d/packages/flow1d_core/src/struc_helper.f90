!----- AGPL --------------------------------------------------------------------
!                                                                               
!  Copyright (C)  Stichting Deltares, 2017-2026.                                
!                                                                               
!  This program is free software: you can redistribute it and/or modify              
!  it under the terms of the GNU Affero General Public License as               
!  published by the Free Software Foundation version 3.                         
!                                                                               
!  This program is distributed in the hope that it will be useful,                  
!  but WITHOUT ANY WARRANTY; without even the implied warranty of               
!  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the                
!  GNU Affero General Public License for more details.                          
!                                                                               
!  You should have received a copy of the GNU Affero General Public License     
!  along with this program.  If not, see <http://www.gnu.org/licenses/>.             
!                                                                               
!  contact: delft3d.support@deltares.nl                                         
!  Stichting Deltares                                                           
!  P.O. Box 177                                                                 
!  2600 MH Delft, The Netherlands                                               
!                                                                               
!  All indications and logos of, and references to, "Delft3D" and "Deltares"
!  are registered trademarks of Stichting Deltares, and remain the property of
!  Stichting Deltares. All rights reserved.
!                                                                               
!-------------------------------------------------------------------------------

module m_struc_helper
   use precision_basics, only: dp
   use m_GlobalParameters

   implicit none(type, external)

   private
   
   public compute_up_and_downstream_parameters
   public compute_furu_for_structures

contains

   !> Determine up and downstream parameters, depending on flow direction for structures.
   !! All input parameters are oriented w.r.t. the flow link's orientation, i.e.,
   !! independent of left-right orientation of the structure itself.
   !! (Motivation: a single structure in 2D may be crossed by multiple flow links, with varying 1->2 orientation.)
   subroutine compute_up_and_downstream_parameters(s1ml, s1mr, alm, arm, qtotal, velheight, &
                                        rholeft, rhoright, crest, hu, hd, uu, ud, flowdir)

      ! Arguments
      real(kind=dp), intent(in) :: s1ml !< Water level at flow link's left side.
      real(kind=dp), intent(in) :: s1mr !< Water level at flow link's right side.
      real(kind=dp), intent(in) :: alm !< Flow area at flow link's left side.
      real(kind=dp), intent(in) :: arm !< Flow area at flow link's right side.
      real(kind=dp), intent(in) :: qtotal !< Total discharge through flow link (in case of compound structures this might be larger than the
                                          !< discharge through the actual structure).
      logical, intent(in) :: velheight !< Indicates whether the velocity height is taken into account or if the water level is used.
      real(kind=dp), intent(out) :: rholeft !< Water density at flow link's  left side of structure (unimplemented).
      real(kind=dp), intent(out) :: rhoright !< Water density at flow link's right side of structure (unimplemented).
      real(kind=dp), intent(in) :: crest !< Crest level.
      real(kind=dp), intent(out) :: hu !< Upstream water level.
      real(kind=dp), intent(out) :: hd !< Downstream water level.
      real(kind=dp), intent(out) :: uu !< Upstream velocity.
      real(kind=dp), intent(out) :: ud !< Downstream velocity.
      real(kind=dp), intent(out) :: flowdir !< Flow direction 1 positive direction, -1 negative direction.
      
      ! Local variables
      real(kind=dp) :: eld
      real(kind=dp) :: elu
      real(kind=dp) :: temp

      rholeft = 1000.0_dp
      rhoright = 1000.0_dp

      hu = s1ml
      hd = s1mr
      
      if (velheight) then
         if (alm < 1.0_dp-6) then
            uu = 0.0_dp
         else
            uu = qtotal / alm
         end if

         if (arm < 1.0_dp-6) then
            ud = 0.0_dp
         else
            ud = qtotal / arm
         end if
      else
         ! Velocity head will be neglected so make velicities zero
         uu = 0.0_dp
         ud = 0.0_dp
      end if
      
      ! Calculate discharge ratio of the last 2 successive iteration steps
      if (hu > crest) then
         elu = hu + (uu * uu) / (2.0_dp * gravity)
      else
         elu = hu
      end if

      if (hd > crest) then
         eld = hd + (ud * ud) / (2.0_dp * gravity)
      else
         eld = hd
      end if

      elu = (elu - crest) * rholeft
      eld = (eld - crest) * rhoright
      
      if (elu >= eld) then
         flowdir = 1.0_dp
      else
         flowdir = -1.0_dp
      end if
      
      ! Water levels & Velocities for reverse flow
      if (flowdir < 0.0_dp) then
         temp = hu
         hu = hd
         hd = temp

         temp = uu
         uu = ud
         ud = temp
      end if
       
   end subroutine compute_up_and_downstream_parameters
   
   !> Calculate FU and RU
   subroutine compute_furu_for_structures(fuL, ruL, s1k2, s1k1, u1L, auL, fr, cu, rhsc, dxdt, dx_struc, hs1w, lambda, Cz)
      ! Arguments
      real(kind=dp), intent(out) :: fuL !< Fu component of momentum equation.
      real(kind=dp), intent(out) :: ruL !< Right hand side component of momentum equation.
      real(kind=dp), intent(in) :: fr !< Structure velocity (u_s).
      real(kind=dp), intent(in) :: cu !< Coefficient for calculating fuL = cu/bu.
      real(kind=dp), intent(in) :: rhsc !< Right hand side term in structure equation.
      real(kind=dp), intent(in) :: s1k2 !< water level s1(k2).
      real(kind=dp), intent(in) :: s1k1 !< water level s1(k1).
      real(kind=dp), intent(in) :: auL !< Flow area of structure.
      real(kind=dp), intent(inout) :: u1L !< Flow velocity on flow link through structure.
      real(kind=dp), intent(in) :: dxdt !< dx/dt
      real(kind=dp), intent(in), optional :: Cz !< Chezy value, used for resistance on structure, see also ::dx_struc.
      real(kind=dp), intent(in), optional :: lambda !< Extra resistance.
      real(kind=dp), intent(in), optional :: hs1w !< Upstream water depth (based on water level).
      real(kind=dp), intent(in), optional :: dx_struc !< Crest length (in flow direction), used only when lambda is 0 or absent. For resistance on structure.
      
      ! Local variables
      real(kind=dp) :: bu
      real(kind=dp) :: du
      real(kind=dp) :: dxfrL

      dxfrL = 0.0_dp
      if (present(Cz) .and. present(lambda) .and. present(hs1w) .and. present(dx_struc)) then
         if (lambda == 0.0_dp .and. Cz > 0.0_dp .and. hs1w > 0.0_dp) then
            dxfrl = dx_struc * gravity / (Cz * Cz * hs1w)
         end if
      end if
      
      bu   = dxdt + (1 + dxfrL) * fr
      du   = u1L * dxdt + rhsc
      fuL  = cu / bu
      ruL  = du / bu
      u1L  = ruL - fuL * (s1k2 - s1k1)
      
   end subroutine compute_furu_for_structures

end module m_struc_helper
