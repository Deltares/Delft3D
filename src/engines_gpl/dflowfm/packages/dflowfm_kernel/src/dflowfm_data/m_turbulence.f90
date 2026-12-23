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

module m_turbulence
   use precision, only: dp

   implicit none(type, external)

   ! Coefficients of turbulence model
   real(kind=dp), parameter :: CMUKEP = 0.09_dp
   real(kind=dp) :: c3e_stable
   real(kind=dp) :: c3e_unstable
   integer, parameter :: SIGDIF = 1
   integer, parameter :: SIGMA_TURBULENT_KINETIC_ENERGY = 1
   integer, parameter :: SIGMA_TURBULENT_KINETIC_ENERGY_INVERSE = 1
   real(kind=dp), parameter :: SIGMA_TURBULENT_KINETIC_ENERGY_DISSIPATION_RATE = 1.3_dp
   real(kind=dp), parameter :: SIGMA_TURBULENT_KINETIC_ENERGY_DISSIPATION_RATE_INVERSE = 1.0_dp / SIGMA_TURBULENT_KINETIC_ENERGY_DISSIPATION_RATE
   real(kind=dp), parameter :: SIGRHO = 0.7_dp !< Buoyancy
   real(kind=dp), parameter :: C2E = 1.92_dp
   real(kind=dp), parameter :: C2T = 1.0_dp - C2E
   real(kind=dp), parameter :: C3T_STABLE = CMUKEP
   real(kind=dp), parameter :: CDE = CMUKEP**0.75_dp
   real(kind=dp) :: c1e
   real(kind=dp) :: c1t
   real(kind=dp) :: c3t_unstable

   real(kind=dp) :: brunt_vaisala_coefficient

   integer, parameter :: kmxx = 2000 !< max dim of nr of vertical layers
   integer, parameter :: mg = 4 !< max dim of nr of sediment fractions

   integer, parameter :: TURB_LAX_ALL = 1
   integer, parameter :: TURB_LAX_CONNECTED = 2

   real(kind=dp) :: dijdij(0:kmxx) !< dudz(k)**2+dvdz(k)**2 vertical shear squared

   real(kind=dp) :: ak(0:kmxx)
   real(kind=dp) :: bk(0:kmxx)
   real(kind=dp) :: ck(0:kmxx)
   real(kind=dp) :: dk(0:kmxx)
   real(kind=dp) :: ek(0:kmxx) ! Reused tridag workspace, contents are not used, but global module variable can prevent stack overflows
   real(kind=dp) :: dz(0:kmxx)
   real(kind=dp) :: dke(0:kmxx)

   real(kind=dp) :: ucxref(kmxx) !< for reference/plotting:
   real(kind=dp) :: ucm(kmxx) !< for reference/plotting:
   real(kind=dp) :: dijdijref(0:kmxx)
   real(kind=dp) :: tkin1ref(0:kmxx)
   real(kind=dp) :: teps1ref(0:kmxx)
   real(kind=dp) :: vicwref(0:kmxx)
   real(kind=dp) :: hcref(kmxx) !< mid-layer heigths
   real(kind=dp) :: hwref(0:kmxx) !< layer interface height, 0=bed

   real(kind=dp), parameter :: MINIMUM_VALUE_K_EPS_TAU = 1e-32_dp
   real(kind=dp) :: tke_min
   real(kind=dp) :: eps_min

   real(kind=dp), allocatable, dimension(:), target :: turbulent_kinetic_energy_wu_old ! [m2/s2] Old turbulent kinetic energy (k) at horizontal flow links at layer interface. {"shape": ["lnkx"]}
   real(kind=dp), allocatable, dimension(:), target :: turbulent_kinetic_energy_wu !< [m2/s2] Turbulent kinetic energy at layer interface u {"location": "edge", "shape": ["lnkx"], "type": "double", "aliases": ["turkin1"], "writable": true}
   real(kind=dp), allocatable, dimension(:), target :: turbulent_kinetic_energy_dissipation_rate_wu_old ! [m2/s3] Old turbulent kinetic energy dissipation rate (epsilon) at horizontal flow links at layer interface. {"shape": ["lnkx"]}
   real(kind=dp), allocatable, dimension(:), target :: turbulent_kinetic_energy_dissipation_rate_wu ! [m2/s3] Turbulent kinetic energy dissipation rate (epsilon) at horizontal flow links at layer interface. {"shape": ["lnkx"]}

   real(kind=dp), allocatable, dimension(:), target :: turbulent_kinetic_energy_ws_old !< [m2/s2] Old turbulent kinetic energy (k) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:), target :: turbulent_kinetic_energy_ws !< [m2/s2] Turbulent kinetic energy (k) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:), target :: turbulent_kinetic_energy_dissipation_rate_ws_old !< [m2/s3] Old turbulent kinetic energy dissipation rate (epsilon) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:), target :: turbulent_kinetic_energy_dissipation_rate_ws !< [m2/s3] Turbulent kinetic energy dissipation rate (epsilon) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}

   real(kind=dp), allocatable, dimension(:) :: vius !< [m2/s] Flowlink-averaged horizontal viscosity (viu) at s-point
   real(kind=dp), allocatable, dimension(:) :: vicwwu !< [m2/s] Vertical eddy viscosity at layer interface at u point
   real(kind=dp), allocatable, target, dimension(:) :: vicwws !< [m2/s] turbulent vertical eddy viscosity at layer interface at s point {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:), target :: vicwws_total !< [m2/s] total vertical eddy viscosity at layer interface at s point {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:), target :: difwws !< [m2/s] turbulent vertical eddy diffusivity of salinity at layer interface at s point {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:), target :: difwws_total !< [m2/s] total vertical eddy diffusivity of salinity at layer interface at s point {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:) :: vicwwu_total !< [m2/s] total vertical eddy viscosity at layer interface at u point
   real(kind=dp), allocatable, dimension(:) :: rich !< Richardson number at velocity-point
   real(kind=dp), allocatable, dimension(:) :: richs !< Richardson number at pressure-point

   real(kind=dp), allocatable, dimension(:), target :: in_situ_density !< [kg/m3] Pressure dependent water density at cell centres
   real(kind=dp), allocatable, dimension(:), target :: potential_density !< [kg/m3] Potential water density at cell centres
   real(kind=dp), dimension(:), pointer :: rho ! [kg/m3] Water density at cell centres
   real(kind=dp), allocatable, dimension(:) :: drhodz !< [kg/m4] Vertical density gradient
   real(kind=dp), allocatable, dimension(:) :: rhosww !< [kg/m3] deviatoric density at vertical interfaces, w points
   real(kind=dp), allocatable, dimension(:) :: rhowat !< [kg/m3] density at cell centres, only salt and temp
   real(kind=dp), allocatable, dimension(:) :: baroclinic_force_prev ! previous step baroclinic force, at u points
   real(kind=dp), allocatable, dimension(:) :: baroclinic_pressures ! baroclinic pressures (/ag), at pressure points
   real(kind=dp), allocatable, dimension(:) :: integrated_baroclinic_pressures ! depth-integrated baroclinic pressures (/ag), at pressure points

   real(kind=dp), allocatable, dimension(:) :: rhou !< density at flow links (kg/m3)

   real(kind=dp) :: Schmidt_number_salinity = 0.7_dp !< Turbulent Schmidt number for salinity
   real(kind=dp) :: Prandtl_number_temperature = 0.7_dp !< Turbulent Prandtl number for temperature
   real(kind=dp) :: Schmidt_number_tracer = 1.0_dp !< Turbulent Schmidt number for tracers

   real(kind=dp), allocatable, dimension(:) :: sigsed !< prandtl schmidt per sediment fraction
   real(kind=dp), allocatable, dimension(:) :: sigdifi !< inverse prandtl schmidt nrs
   real(kind=dp), allocatable, dimension(:) :: wsf !< fall velocities of all numconst constituents

   real(kind=dp), allocatable, dimension(:), target :: sum_of_discharge_times_turbulent_kinetic_energy_ws !< [m5/s3] Sum of inflowing discharge times turbulent kinetic energy (k) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:), target :: sum_of_discharge_times_turbulent_dissipation_ws !< [m5/s4] Sum of inflowing discharge times turbulent dissipation (epsilon) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
   real(kind=dp), allocatable, dimension(:), target :: sum_of_inflowing_discharges_ws !< [m3/s] Sum of inflowing discharges at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
   
   real(kind=dp), allocatable, dimension(:) :: ustbs ! [m/s] Bed friction velocity at the cell centre (only used for iturbulencemodel=5)
   real(kind=dp), allocatable, dimension(:) :: ustws ! [m/s] Water-surface friction velocity at the cell centre (only used for iturbulencemodel=5)

   integer, allocatable :: ln0(:, :) !< links in transport trimmed to minimum of ktop,ktop0 for z-layers

   real(kind=dp), parameter :: BACKGROUND_DIFFUSION_ON = 1.0_dp
   real(kind=dp), parameter :: BACKGROUND_DIFFUSION_OFF = 0.0_dp

contains

   !> Sets (underived) variables in this module to their default values.
   subroutine default_turbulence()
      use m_physcoef, only: VON_KARMAN
      c1e = c2e - VON_KARMAN**2 / (SIGMA_TURBULENT_KINETIC_ENERGY_DISSIPATION_RATE * sqrt(cmukep))
      c1t = (1.0_dp - c1e) * cmukep
      c3t_unstable = (1.0_dp - c1e) * cmukep
      c3e_stable = 0.0_dp
      c3e_unstable = c1e ! Can be overriden by user and is therefore not a derived coefficient

      tke_min = MINIMUM_VALUE_K_EPS_TAU
      eps_min = MINIMUM_VALUE_K_EPS_TAU
   end subroutine default_turbulence

   !> Calculates derived coefficients for turbulence
   subroutine calculate_derived_coefficients_turbulence()
      use m_physcoef, only: rhomean, ag

      brunt_vaisala_coefficient = -ag / (SIGRHO * rhomean)

   end subroutine calculate_derived_coefficients_turbulence

end module m_turbulence
