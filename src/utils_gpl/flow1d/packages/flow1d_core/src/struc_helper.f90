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
         water_level_left_side, water_level_right_side, flow_area_left_side, flow_area_right_side, &
         total_discharge_through_flow_link, include_velocity_height, density_left_side, density_right_side, &
         crest_level, upstream_water_level, downstream_water_level, upstream_velocity, downstream_velocity, flow_direction &
      )

      ! Arguments
      real(kind=dp), intent(in) :: water_level_left_side !< [m] Water level at flow link's left side.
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

      upstream_water_level = water_level_left_side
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
   subroutine compute_furu_for_structures( &
         fu_component, velocity_intercept, water_level_left_side, water_level_right_side, flow_velocity_on_flow_link, &
         structure_velocity, water_level_forcing_coef, structure_right_hand_side_correction, flow_link_length_over_time_step, &
         crest_length, upstream_water_depth, extra_resistance, chezy_coef &
      )
      ! Arguments
      real(kind=dp), intent(out) :: fu_component !< Fu component of momentum equation.
      real(kind=dp), intent(out) :: velocity_intercept !< Right hand side component of momentum equation.
      real(kind=dp), intent(in) :: structure_velocity !< [m/s] Structure velocity (u_s).
      real(kind=dp), intent(in) :: water_level_forcing_coef !< Coefficient for calculating fu_component = water_level_forcing_coef/momentum_denominator.
      real(kind=dp), intent(in) :: structure_right_hand_side_correction !< Right hand side term in structure equation.
      real(kind=dp), intent(in) :: water_level_left_side !< [m] Water level at flow link's left side.
      real(kind=dp), intent(in) :: water_level_right_side !< [m] Water level at flow link's right side.
      real(kind=dp), intent(inout) :: flow_velocity_on_flow_link !< [m/s] Flow velocity on flow link through structure.
      real(kind=dp), intent(in) :: flow_link_length_over_time_step !< [m/s] Flow-link length divided by the time step.
      real(kind=dp), intent(in), optional :: chezy_coef !< Chézy coefficient used to compute resistance on structure, see also ::crest_length.
      real(kind=dp), intent(in), optional :: extra_resistance !< Extra resistance. Nonzero value disables Chézy correction.
      real(kind=dp), intent(in), optional :: upstream_water_depth !< [m] Upstream water depth (based on water level).
      real(kind=dp), intent(in), optional :: crest_length !< [m] Crest length (in flow direction), used only when extra_resistance is 0 or absent. For resistance on structure.
      
      ! Local variables
      real(kind=dp) :: momentum_denominator
      real(kind=dp) :: momentum_right_hand_side
      real(kind=dp) :: chezy_resistance_factor

      chezy_resistance_factor = 0.0_dp
      if (present(chezy_coef) .and. present(extra_resistance) .and. present(upstream_water_depth) .and. present(crest_length)) then
         if (extra_resistance == 0.0_dp .and. chezy_coef > 0.0_dp .and. upstream_water_depth > 0.0_dp) then
            chezy_resistance_factor = crest_length * gravity / (chezy_coef * chezy_coef * upstream_water_depth)
         end if
      end if
      
      momentum_denominator = flow_link_length_over_time_step + (1 + chezy_resistance_factor) * structure_velocity
      momentum_right_hand_side = flow_velocity_on_flow_link * flow_link_length_over_time_step + structure_right_hand_side_correction
      fu_component = water_level_forcing_coef / momentum_denominator
      velocity_intercept = momentum_right_hand_side / momentum_denominator
      flow_velocity_on_flow_link = velocity_intercept - fu_component * (water_level_left_side - water_level_right_side)
      
   end subroutine compute_furu_for_structures

end module m_struc_helper
