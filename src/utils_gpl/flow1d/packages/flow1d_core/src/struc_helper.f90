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
      double precision, intent(in   ) :: s1ml          !< Water level at flow link's left side.
      double precision, intent(in   ) :: s1mr          !< Water level at flow link's right side.
      double precision, intent(in   ) :: alm           !< Flow area at flow link's left side.
      double precision, intent(in   ) :: arm           !< Flow area at flow link's right side.
      double precision, intent(in   ) :: qtotal        !< Total discharge through flow link (in case of compound structures this might be larger than the
                                                       !< discharge through the actual structure).
      logical,          intent(in   ) :: velheight     !< Indicates whether the velocity height is taken into account or if the water level is used.
      double precision, intent(  out) :: rholeft       !< Water density at flow link's  left side of structure (unimplemented).
      double precision, intent(  out) :: rhoright      !< Water density at flow link's right side of structure (unimplemented).
      double precision, intent(in   ) :: crest         !< Crest level.
      double precision, intent(  out) :: hu            !< Upstream water level.
      double precision, intent(  out) :: hd            !< Downstream water level.
      double precision, intent(  out) :: uu            !< Upstream velocity.
      double precision, intent(  out) :: ud            !< Downstream velocity.
      double precision, intent(  out) :: flowdir       !< Flow direction 1 positive direction, -1 negative direction.
      
      ! Local variables
      double precision               :: eld
      double precision               :: elu
      double precision               :: temp

      rholeft = 1000.0D0
      rhoright = 1000.0D0

      hu = s1ml
      hd = s1mr
      
      if (velheight) then
         if (alm < 1.0D-6) then
            uu = 0.D0
         else
            uu = qtotal / alm
         end if

         if (arm < 1.0D-6) then
            ud = 0.0D0
         else
            ud = qtotal / arm
         end if
      else
         ! Velocity head will be neglected so make velicities zero
         uu = 0.0D0
         ud = 0.0D0
      end if
      
      ! Calculate discharge ratio of the last 2 successive iteration steps
      if (hu > crest) then
         elu = hu + (uu * uu) / (2.0d0 * gravity)
      else
         elu = hu
      end if

      if (hd > crest) then
         eld = hd + (ud * ud) / (2.0d0 * gravity)
      else
         eld = hd
      end if

      elu = (elu - crest) * rholeft
      eld = (eld - crest) * rhoright
      
      if (elu >= eld) then
         flowdir = 1.0d0
      else
         flowdir = -1.0d0
      end if
      
      ! Water levels & Velocities for reverse flow
      if (flowdir < 0.0d0) then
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
      double precision, intent(out)             :: fuL      !< Fu component of momentum equation.
      double precision, intent(out)             :: ruL      !< Right hand side component of momentum equation.
      double precision, intent(in)              :: fr       !< Structure velocity (u_s).
      double precision, intent(in)              :: cu       !< Coefficient for calculating fuL = cu/bu.
      double precision, intent(in)              :: rhsc     !< Right hand side term in structure equation.
      double precision, intent(in)              :: s1k2     !< water level s1(k2).
      double precision, intent(in)              :: s1k1     !< water level s1(k1).
      double precision, intent(in)              :: auL      !< Flow area of structure.
      double precision, intent(inout)           :: u1L      !< Flow velocity on flow link through structure.
      double precision, intent(in)              :: dxdt     !< dx/dt
      double precision, intent(in), optional    :: Cz       !< Chezy value, used for resistance on structure, see also ::dx_struc.
      double precision, intent(in), optional    :: lambda   !< Extra resistance.
      double precision, intent(in), optional    :: hs1w     !< Upstream water depth (based on water level).
      double precision, intent(in), optional    :: dx_struc !< Crest length (in flow direction), used only when lambda is 0 or absent. For resistance on structure.
      
      ! Local variables
      double precision                 :: bu
      double precision                 :: du
      double precision                 :: dxfrL

      dxfrL = 0d0
      if (present(Cz) .and. present(lambda) .and. present(hs1w) .and. present(dx_struc)) then
         if (lambda == 0d0 .and. Cz > 0d0 .and. hs1w > 0d0) then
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
