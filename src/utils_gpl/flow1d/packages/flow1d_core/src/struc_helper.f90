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
   subroutine compute_up_and_downstream_parameters( &
         waterlevel_flow_link_left_side, water_level_right_side, flow_area_left_side, flow_area_right_side, &
         total_discharge_through_flow_link, include_velocity_height, density_left_side, density_right_side, &
         crest_level, upstream_water_level, downstream_water_level, upstream_velocity, downstream_velocity, flow_direction &
      )

      ! Arguments
      real(kind=dp), intent(in) :: waterlevel_flow_link_left_side !< [m] Water level at flow link's left side.
      real(kind=dp), intent(in) :: water_level_right_side !< [m] Water level at flow link's right side.
      real(kind=dp), intent(in) :: flow_area_left_side !< [m2] Flow area at flow link's left side.
      real(kind=dp), intent(in) :: flow_area_right_side !< [m2] Flow area at flow link's right side.
      real(kind=dp), intent(in) :: total_discharge_through_flow_link !< [m3/s] Total discharge through flow link
         !<(in case of compound structures this might be larger than the discharge through the actual structure).
      logical, intent(in) :: include_velocity_height !< Indicates whether the velocity height is taken into account or if the water level is used.
      real(kind=dp), intent(out) :: density_left_side !< [kg/m3] Water density at flow link's left side of structure (unimplemented).
      real(kind=dp), intent(out) :: density_right_side !< [kg/m3] Water density at flow link's right side of structure (unimplemented).
      real(kind=dp), intent(in) :: crest_level !< [m] Crest level.
      real(kind=dp), intent(out) :: upstream_water_level !< [m] Upstream water level.
      real(kind=dp), intent(out) :: downstream_water_level !< [m] Downstream water level.
      real(kind=dp), intent(out) :: upstream_velocity !< [m/s] Upstream velocity.
      real(kind=dp), intent(out) :: downstream_velocity !< [m/s] Downstream velocity.
      real(kind=dp), intent(out) :: flow_direction !< [-] Flow direction 1 positive direction, -1 negative direction.
      
      ! Local variables
      real(kind=dp) :: downstream_energy_level !< [m] Downstream energy level.
      real(kind=dp) :: upstream_energy_level !< [m] Upstream energy level.
      real(kind=dp) :: temp !< Temporary variable.

      density_left_side = 1000.0_dp
      density_right_side = 1000.0_dp

      upstream_water_level = waterlevel_flow_link_left_side
      downstream_water_level = water_level_right_side
      
      if (include_velocity_height) then
         if (flow_area_left_side < 1.0e-6_dp) then
            upstream_velocity = 0.0_dp
         else
            upstream_velocity = total_discharge_through_flow_link / flow_area_left_side
         end if

         if (flow_area_right_side < 1.0e-6_dp) then
            downstream_velocity = 0.0_dp
         else
            downstream_velocity = total_discharge_through_flow_link / flow_area_right_side
         end if
      else
         ! Velocity head will be neglected so make velicities zero
         upstream_velocity = 0.0_dp
         downstream_velocity = 0.0_dp
      end if
      
      ! Calculate discharge ratio of the last 2 successive iteration steps
      if (upstream_water_level > crest_level) then
         upstream_energy_level = upstream_water_level + (upstream_velocity * upstream_velocity) / (2.0_dp * gravity)
      else
         upstream_energy_level = upstream_water_level
      end if

      if (downstream_water_level > crest_level) then
         downstream_energy_level = downstream_water_level + (downstream_velocity * downstream_velocity) / (2.0_dp * gravity)
      else
         downstream_energy_level = downstream_water_level
      end if

      upstream_energy_level = (upstream_energy_level - crest_level) * density_left_side
      downstream_energy_level = (downstream_energy_level - crest_level) * density_right_side
      
      if (upstream_energy_level >= downstream_energy_level) then
         flow_direction = 1.0_dp
      else
         flow_direction = -1.0_dp
      end if
      
      ! Water levels & velocities for reverse flow
      if (flow_direction < 0.0_dp) then
         temp = upstream_water_level
         upstream_water_level = downstream_water_level
         downstream_water_level = temp

         temp = upstream_velocity
         upstream_velocity = downstream_velocity
         downstream_velocity = temp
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
