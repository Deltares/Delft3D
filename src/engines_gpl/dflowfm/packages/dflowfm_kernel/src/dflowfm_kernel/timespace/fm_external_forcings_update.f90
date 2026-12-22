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

module fm_external_forcings_update
   use timers, only: timstrt, timstop
   use m_flowtimes, only: handle_ext, irefdate, tunit, time1
   use m_flowgeom, only: ndx, lnx
   use m_meteo, only: ec_gettimespacevalue, ecgetvalues, twav, success, air_pressure, pavbnd, ja_airdensity, item_air_density, &
                      air_density, ja_computed_airdensity, item_airpressure, item_air_temperature, air_temperature, &
                      item_dew_point_temperature, dew_point_temperature, update_wind_stress_each_time_step, temperature_model, &
                      TEMPERATURE_MODEL_EXCESS, TEMPERATURE_MODEL_COMPOSITE, ja_friction_coefficient_time_dependent, item_frcu, frcu, tzone, &
                      ecsupporttimeunitconversionfactor, ncdamsg, item_damlevel, zcdam, ncgensg, item_generalstructure, zcgen, npumpsg, &
                      item_pump, qpump, item_longculvert_valve_relative_opening, nvalv, item_valve1d, jatidep, jaselfal, ecinstanceptr, &
                      item_lateraldischarge, npumpswithlevels, item_discharge_salinity_temperature_sorsin, &
                      item_sourcesink_discharge, item_sourcesink_constituent_delta, jasubsupl, jaheat_eachstep, jacali, jatrt, stm_included, &
                      jased, item_nudge_temperature, ec_undef_int, janudge, itempforcingtyp, item_relative_humidity, &
                      item_solar_radiation, item_cloudiness, &
                      item_long_wave_radiation, item_sensible_heat_flux, item_latent_heat_flux, &
                      relative_humidity, calculate_relative_humidity, jawave, waveforcing, message, &
                      dump_ec_message_stack, level_error, hwav, hwavcom, phiwav, sxwav, sywav, sbxwav, sbywav, dsurf, dwcap, mxwav, mywav, hs, epshu, &
                      twavcom, flow_without_waves, nbndu, kbndu, nbndz, kbndz, nbndn, kbndn, item_hrms, ecgetvalues, item_tp, item_dir, item_fx, &
                      item_fy, item_wsbu, item_mx, item_my, uorbwav, item_ubot, item_dissurf, item_diswcap, item_wsbv, item_distot, distot, ecgetvalues, &
                      item_sea_ice_area_fraction, item_sea_ice_thickness, jarain, item_rainfall, item_rainfall_rate, item_pump_capacity, &
                      item_culvert_valveopeningheight, item_weir_crestlevel, item_orifice_crestlevel, item_orifice_gateloweredgelevel, &
                      item_gate_crestlevel, item_gate_gateloweredgelevel, item_gate_gateHeight, item_gate_gateopeningwidth, item_general_structure_crestlevel, &
                      item_general_structure_gateloweredgelevel, item_general_structure_gateHeight, item_general_structure_crestwidth, item_general_structure_gateopeningwidth, &
                      item_dambreak_crestlevel, item_dambreak_breachwidth, &
                      sdu_first, subsupl_tp, subsupl, item_subsiduplift, subsupl_t0, nbndt, kbndt, air_sea_interaction_model, &
                      AIR_SEA_INTERACTION_MODEL_MOST, wx, wy, wcharnock, item_sea_surface_temperature, TEMPERATURE_MODEL_NONE  
                      ! tzone is used in subroutines below, no-use warning and can be ignored
   use m_source_sink, only: source_sinks, source_sink_all_discharges
   use ieee_arithmetic, only: ieee_is_nan
   use m_bedform, only: bfm_included, bfmpar
   use dfm_error, only: dfm_noerr, dfm_extforcerror
   use m_calibration, only: calibration_backup_frcu
   use unstruc_channel_flow, only: network
   use time_class, only: c_time, ecgetvalues
   use m_longculverts_data, only: nlongculverts
   use m_nearfield, only: nearfield_mode, NEARFIELD_UPDATED, addNearfieldData
   use m_airdensity, only: get_airdensity
   use m_laterals, only: numlatsg
   use m_physcoef, only: BACKGROUND_AIR_PRESSURE
   use m_flow_initwaveforcings_runtime, only: flow_initwaveforcings_runtime
   use m_waveconst
   use m_waves, only: offline_wave_input_requirements
   use m_alloc, only: realloc

   implicit none(type, external)

   private

   integer, parameter :: HUMIDITY_AIRTEMPERATURE_CLOUDINESS = 1
   integer, parameter :: HUMIDITY_AIRTEMPERATURE_CLOUDINESS_SOLARRADIATION = 2
   integer, parameter :: DEWPOINT_AIRTEMPERATURE_CLOUDINESS = 3
   integer, parameter :: DEWPOINT_AIRTEMPERATURE_CLOUDINESS_SOLARRADIATION = 4

   integer :: ierr !< error flag
   logical :: l_set_frcu_mor = .false.
   logical :: first_time_wind

   character(len=255) :: tmpstr
   type(c_time) :: ecTime !< Time in EC-module

   ! variables for processing the pump with levels, SOBEK style
   logical :: success_copy

   public :: set_external_forcings
   public :: compute_air_water_interaction_most_fluxes
   public :: update_sea_surface_temperature
   public :: prepare_air_pressure_temperature_dew_point_temperature
   public :: update_pseudo_pressure_and_water_level_correction
   public :: prepare_wind
   public :: calculate_wind_stresses

contains

   !> set field oriented boundary conditions
   subroutine set_external_forcings(time_in_seconds, initialization, iresult)
      use m_calibration_update, only: calibration_update
      use m_flow_settidepotential, only: flow_settidepotential
      use precision, only: dp
      use m_structures, only: jaoldstr
      use m_update_zcgen_widths_and_heights, only: update_zcgen_widths_and_heights
      use m_update_pumps_with_levels, only: update_pumps_with_levels
      use m_heatfluxes, only: spatial_secchi_depth, secchi_depth_is_time_varying
      use m_heatu, only: heatu
      use m_flow_trachyupdate, only: flow_trachyupdate
      use m_flow_trachy_needs_update, only: flow_trachy_needs_update
      use m_set_frcu_mor, only: set_frcu_mor
      use m_physcoef, only: BACKGROUND_AIR_PRESSURE
      use m_transportdata, only: numconst
      use m_calbedform, only: fm_calbf, fm_calksc
      use m_meteo, only: item_bubblescreen_discharge, item_secchi_depth
      use m_missing, only: dmiss
      use m_bubblescreen, only: update_bubblescreen_discharge_wrapper
      use fm_external_forcings_data, only: bubblescreens, bubblescreen_air_discharge
      use fm_external_forcings_utils, only: print_error_message
      use m_flowparameters, only: air_sea_interaction_model, AIR_SEA_INTERACTION_MODEL_MOST

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds
      logical, intent(in) :: initialization !< initialization phase
      integer, intent(out) :: iresult !< Integer error status: DFM_NOERR==0 if succesful.

      ! Local variables
      integer :: i
      integer :: i_const
      real(kind=dp), dimension(:), pointer :: source_sink_all_discharges_1d !< 1D pointer view of 2D source_sink_all_discharges array
      real(kind=dp), dimension(:), allocatable :: zcgen_legacy_kx3 !< Legacy 3-slot generalstructure buffer: crest level, gate lower edge level, gate opening width.

      ! Initialization
      success = .true.

      call timstrt('External forcings', handle_ext)

      if (jaoldstr > 0 .and. ncgensg > 0) then
         allocate (zcgen_legacy_kx3(ncgensg * 3))
         zcgen_legacy_kx3 = dmiss
      end if

      if (allocated(air_pressure)) then
         ! Set the initial value to PavBnd (if provided by user) or BACKGROUND_AIR_PRESSURE with each update.
         ! An initial/reference value is required since .spw files may contain pressure drops/differences.
         ! air_pressure may later be overridden by spatially varying air pressure values.
         if (PavBnd > 0) then
            air_pressure(:) = PavBnd
         else
            air_pressure(:) = BACKGROUND_AIR_PRESSURE
         end if
      end if

      call retrieve_icecover(time_in_seconds)

      if (ja_airdensity > 0) then
         call get_timespace_value_by_item_and_consider_success_value(item_air_density, time_in_seconds)
      end if
      if (ja_computed_airdensity == 1 .or. air_sea_interaction_model == AIR_SEA_INTERACTION_MODEL_MOST) then
         call prepare_air_pressure_temperature_dew_point_temperature(time_in_seconds)
      end if

      if (ja_computed_airdensity == 1) then
         ! Compute air_density based on air_pressure, air_temperature and dew_point_temperature
         call get_airdensity(air_pressure, air_temperature, dew_point_temperature, air_density, iresult)
      end if

      call update_pseudo_pressure_and_water_level_correction(time_in_seconds, iresult)
      if (iresult /= DFM_NOERR) then
         call timstop(handle_ext)
         return
      end if

      call prepare_wind(time_in_seconds, iresult)
      if (iresult /= DFM_NOERR) then
         return
      end if

      ! Update nudging temperature (and salinity)
      if (item_nudge_temperature /= ec_undef_int .and. janudge > 0) then
         success = success .and. ec_gettimespacevalue(ecInstancePtr, item_nudge_temperature, irefdate, tzone, tunit, time_in_seconds)
      end if
      if (initialization) then
         call initialize_salinity_and_temperature_with_nudge_variables()
      end if

      ! Set humidity or dewpoint, airtemperature and cloudiness forcings for composite heat flux model
      if (temperature_model == TEMPERATURE_MODEL_COMPOSITE .or. &
          (temperature_model == TEMPERATURE_MODEL_NONE .and. &
          air_sea_interaction_model == AIR_SEA_INTERACTION_MODEL_MOST)) then
         call update_temperature_forcings(time_in_seconds)
      end if

      if (air_sea_interaction_model == AIR_SEA_INTERACTION_MODEL_MOST) then
         call update_sea_surface_temperature(time_in_seconds)
         call compute_air_water_interaction_most_fluxes(initialization)
      end if

      if (update_wind_stress_each_time_step == 0) then ! Update wind in set_external_forcing (each user timestep)
         call calculate_wind_stresses(iresult)
         if (iresult /= DFM_NOERR) then
            return
         end if
      end if

      if (ja_friction_coefficient_time_dependent > 0) then
         call get_timespace_value_by_item_and_array(item_frcu, frcu, time_in_seconds)
      end if

      if (secchi_depth_is_time_varying) then
         call get_timespace_value_by_item_and_array(item_secchi_depth, spatial_secchi_depth, time_in_seconds)
      end if

      call ecTime%set4(time_in_seconds, irefdate, tzone, ecSupportTimeUnitConversionFactor(tunit))

      call set_wave_parameters(initialization)

      call retrieve_rainfall(time_in_seconds)

      if (ncdamsg > 0) then
         call get_timespace_value_by_item_array_consider_success_value(item_damlevel, zcdam, time_in_seconds)
      end if

      if (ncgensg > 0) then
         if (jaoldstr > 0) then
            ! Old ext-style generalstructure forcing still supplies 3 values per structure.
            call get_timespace_value_by_item_array_consider_success_value(item_generalstructure, zcgen_legacy_kx3, time_in_seconds)

            ! Remap legacy slots 1:3 onto zcgen slots 1, 2 and 4, leaving slot 3
            ! available for the newer time-varying gate height.
            do i = 0, ncgensg - 1
               zcgen(i * 4 + 1) = merge(zcgen_legacy_kx3(i * 3 + 1), zcgen(i * 4 + 1), zcgen_legacy_kx3(i * 3 + 1) /= dmiss)
               zcgen(i * 4 + 2) = merge(zcgen_legacy_kx3(i * 3 + 2), zcgen(i * 4 + 2), zcgen_legacy_kx3(i * 3 + 2) /= dmiss)
               zcgen(i * 4 + 4) = merge(zcgen_legacy_kx3(i * 3 + 3), zcgen(i * 4 + 4), zcgen_legacy_kx3(i * 3 + 3) /= dmiss)
            end do
         else
            call get_timespace_value_by_item_array_consider_success_value(item_generalstructure, zcgen, time_in_seconds)
         end if

         call update_zcgen_widths_and_heights() ! TODO: replace by Jan's LineStructure from channel_flow
      end if

      if (npumpsg > 0) then
         call get_timespace_value_by_item_array_consider_success_value(item_pump, qpump, time_in_seconds)
      end if

      call update_network_data(time_in_seconds)

      if (nlongculverts > 0) then
         call get_timespace_value_by_item_and_consider_success_value(item_longculvert_valve_relative_opening, time_in_seconds)
      end if

      if (nvalv > 0) then
         call get_timespace_value_by_item_and_consider_success_value(item_valve1D, time_in_seconds)
      end if

      if (jatidep > 0 .or. jaselfal > 0) then
         call flow_settidepotential(time_in_seconds / 60.0_dp)
      end if

      if (numlatsg > 0) then
         success = success .and. ec_gettimespacevalue(ecInstancePtr, item_lateraldischarge, irefdate, tzone, tunit, time_in_seconds) ! 'lateral(_)discharge'
      end if

      !Pump with levels, outside OpenMP region
      if (nPumpsWithLevels > 0) then
         call update_pumps_with_levels()
      end if

      if (source_sinks%num_total > 0) then
         ! Create 1D pointer view of 2D source_sink_all_discharges array to pass to ec_gettimespacevalue
         ! This avoids copying while satisfying the 1D array interface requirement
         source_sink_all_discharges_1d(1:size(source_sink_all_discharges)) => source_sink_all_discharges

         success = success .and. ec_gettimespacevalue(ecInstancePtr, item_discharge_salinity_temperature_sorsin, irefdate, tzone, tunit, time_in_seconds, source_sink_all_discharges_1d)

         !success = success .and. ec_gettimespacevalue(ecInstancePtr, item_sourcesink_discharge, irefdate, tzone, tunit, time_in_seconds)
         call get_timespace_value_by_item_and_consider_success_value(item_sourcesink_discharge, time_in_seconds)
         do i_const = 1, numconst
            call get_timespace_value_by_item_and_consider_success_value(item_sourcesink_constituent_delta(i_const), time_in_seconds)
         end do
      end if

      if (size(bubblescreen_air_discharge) > 0) then
         call get_timespace_value_by_item_and_consider_success_value(item_bubblescreen_discharge, time_in_seconds)
      end if

      if (jasubsupl > 0) then
         call update_subsidence_and_uplift_data(time_in_seconds)
      end if

      if (nearfield_mode == NEARFIELD_UPDATED) then
         call addNearfieldData()
      end if

      call timstop(handle_ext)

      if (.not. success) then
         iresult = DFM_EXTFORCERROR
         call print_error_message(time_in_seconds)
         return
      end if

      if (temperature_model == TEMPERATURE_MODEL_EXCESS .or. temperature_model == TEMPERATURE_MODEL_COMPOSITE) then
         if (jaheat_eachstep == 0) then
            call heatu(time_in_seconds / 3600.0_dp)
         end if
      end if

      if (bfm_included .and. .not. initialization) then
         if (bfmpar%lfbedfrm) then
            call fm_calbf() 
         end if
      end if

      if (bfmpar%lfbedfrmrou .and. .not. initialization) then ! .true. if van rijn 2004 or trachy contains ripple roughness
         call fm_calksc()
      end if

      if ((jacali == 1) .and. initialization) then
         ! Make backup of roughness factor after initialisation of frcu
         call calibration_backup_frcu()
      end if

      if (jatrt == 1) then
         if (flow_trachy_needs_update(time1)) then
            call flow_trachyupdate() ! perform a trachy update step
            l_set_frcu_mor = .true.
         end if
      end if

      if (jacali == 1) then
         ! update calibration definitions and factors on links
         call calibration_update()
         l_set_frcu_mor = .true.
      end if

      if (stm_included) then
         if ((jased > 0) .and. l_set_frcu_mor) then
            call set_frcu_mor(1) !otherwise frcu_mor is set in getprof_1d()
            call set_frcu_mor(2)
         end if
      end if

      if (allocated(bubblescreens) .and. .not. initialization) then
         call update_bubblescreen_discharge_wrapper()
      end if

      iresult = DFM_NOERR

   end subroutine set_external_forcings

   !> initialize salinity and temperature with nudge variables
   subroutine initialize_salinity_and_temperature_with_nudge_variables()
      use m_flowparameters, only: janudge, jainiwithnudge
      use m_set_nudgerate, only: set_nudgerate
      use m_set_saltem_nudge, only: set_saltem_nudge
      use m_nudge, only: nudge_temperature, nudge_salinity, nudge_rate, nudge_time

      if (janudge == 1) then ! and here last actions on sal/tem nudging, before we set rho
         call set_nudgerate()
         if (jainiwithnudge > 0) then
            call set_saltem_nudge()
            if (jainiwithnudge == 2) then
               janudge = 0
               deallocate (nudge_temperature, nudge_salinity, nudge_rate, nudge_time)
            end if
         end if
      end if

   end subroutine initialize_salinity_and_temperature_with_nudge_variables

   !> compute fluxes based on Monin-Obukhov Stability Theory
   subroutine compute_air_water_interaction_most_fluxes(initialization)
      use precision, only: dp
      use m_alloc, only: realloc
      use m_flowgeom, only: ndx, lnx, csu, snu
      use m_get_surface_temperature, only: get_surface_temperature
      use m_get_surface_salinity, only: get_surface_salinity, get_salinity_reduction_factor_saturation_humidity
      use m_flowgeom_interpolate, only: link_to_node_vector, link_to_node_scalar
      use m_atmospheric_stability, only: atmospheric_stability
      use m_relative_wind, only: compute_wind_relative_to_surface_on_link
      use m_wind, only: relativewind
      use m_flow, only: ltop, u1, v
      use physicalconsts, only: celsius_to_kelvin
      use m_flowparameters, only: salinity_reduction_factor_saturation_humidity, &
                                  salinity_dependent_evaporation_method, SALINITY_DEPENDENT_EVAPORATION_LINEAR

      ! Arguments
      logical, intent(in) :: initialization !< initialization phase

      ! Local variables
      real(kind=dp), dimension(:), allocatable, save :: surface_temperature
      real(kind=dp), dimension(:), allocatable, save :: windx, windy, charnock
      real(kind=dp), dimension(:), allocatable, save :: surface_temperature_kelvin, air_temperature_kelvin, dew_point_temperature_kelvin
      real(kind=dp), dimension(:), allocatable, save :: surface_salinity
      real(kind=dp), dimension(lnx) :: windx_link, windy_link

      if (.not. allocated(windx)) then
         allocate (windx(ndx))
         allocate (windy(ndx))
         allocate (charnock(ndx))
         allocate (surface_temperature(ndx))
         allocate (surface_temperature_kelvin(ndx))
         allocate (air_temperature_kelvin(ndx))
         allocate (dew_point_temperature_kelvin(ndx))
      end if

      call compute_wind_relative_to_surface_on_link(wx(1:lnx), wy(1:lnx), relativewind, u1(ltop(1:lnx)), v(ltop(1:lnx)), &
                                                    csu(1:lnx), snu(1:lnx), windx_link, windy_link)
      call link_to_node_vector(windx_link, windy_link, windx, windy, ndx)
      if (.not. allocated(wcharnock%values)) then
         call realloc(wcharnock%values, lnx, keepexisting=.true., fill=wcharnock%scalar)
      end if
      call link_to_node_scalar(wcharnock%values, charnock, ndx)

      call get_surface_temperature(surface_temperature, initialization)
      surface_temperature_kelvin = celsius_to_kelvin(surface_temperature)
      air_temperature_kelvin = celsius_to_kelvin(air_temperature)
      dew_point_temperature_kelvin = celsius_to_kelvin(dew_point_temperature)

      if (salinity_dependent_evaporation_method == SALINITY_DEPENDENT_EVAPORATION_LINEAR) then
         if (.not. allocated(salinity_reduction_factor_saturation_humidity%values)) then
            call realloc(salinity_reduction_factor_saturation_humidity%values, ndx, keepexisting=.false., fill=salinity_reduction_factor_saturation_humidity%scalar)
         end if
         if (.not. allocated(surface_salinity)) then
            call realloc(surface_salinity, ndx, keepexisting=.false., fill=0.0_dp)
         end if
         call get_surface_salinity(surface_salinity, initialization)
         call get_salinity_reduction_factor_saturation_humidity(surface_salinity, salinity_reduction_factor_saturation_humidity%values)
      end if

      call atmospheric_stability%compute_scales_and_fluxes(windx, windy, air_temperature_kelvin, dew_point_temperature_kelvin, &
                                     air_pressure, charnock, surface_temperature_kelvin, salinity_reduction_factor_saturation_humidity)
   end subroutine compute_air_water_interaction_most_fluxes

   !> Update the relative humidity, dew point temperature, air temperature, cloudiness, solar radiation, and long wave radiation forcings used in the composite heat flux model
   subroutine update_temperature_forcings(time_in_seconds)
      use precision, only: dp
      use messagehandling, only: LEVEL_ERROR, mess
      use m_ec_parameters, only: ec_undef_int

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      ! Local variables
      logical :: foundtempforcing

      ! Update arrays relative_humidity, air_temperature and cloudiness in a single method call.
      ! Nothing happens in case quantity 'humidity_airtemperature_cloudiness' has never been added through ec_addtimespacerelation.
      select case (itempforcingtyp)
      case (HUMIDITY_AIRTEMPERATURE_CLOUDINESS)
         call get_timespace_value_by_name_and_consider_success_value('humidity_airtemperature_cloudiness', time_in_seconds)
      case (HUMIDITY_AIRTEMPERATURE_CLOUDINESS_SOLARRADIATION)
         call get_timespace_value_by_name_and_consider_success_value('humidity_airtemperature_cloudiness_solarradiation', time_in_seconds)
      case (DEWPOINT_AIRTEMPERATURE_CLOUDINESS)
         call get_timespace_value_by_name_and_consider_success_value('dewpoint_airtemperature_cloudiness', time_in_seconds)
      case (DEWPOINT_AIRTEMPERATURE_CLOUDINESS_SOLARRADIATION)
         call get_timespace_value_by_name_and_consider_success_value('dewpoint_airtemperature_cloudiness_solarradiation', time_in_seconds)
      end select

      foundtempforcing = (itempforcingtyp >= 1 .and. itempforcingtyp <= 4)

      if (item_relative_humidity /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value(item_relative_humidity, time_in_seconds)
         foundtempforcing = .true.
      end if
      if (item_air_temperature /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value(item_air_temperature, time_in_seconds)
         foundtempforcing = .true.
      end if
      if (item_solar_radiation /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value(item_solar_radiation, time_in_seconds)
         foundtempforcing = .true.
      end if
      if (item_cloudiness /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value(item_cloudiness, time_in_seconds)
         foundtempforcing = .true.
      end if
      if (item_long_wave_radiation /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value(item_long_wave_radiation, time_in_seconds)
         foundtempforcing = .true.
      end if
      if (item_sensible_heat_flux /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value(item_sensible_heat_flux, time_in_seconds)
         foundtempforcing = .true.
      end if
      if (item_latent_heat_flux /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value(item_latent_heat_flux, time_in_seconds)
         foundtempforcing = .true.
      end if
      if (item_dew_point_temperature /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value(item_dew_point_temperature, time_in_seconds)
         foundtempforcing = .true.
         ! Conversion to relative humidity is required for heatun.f90. The dew_point_temperature and air_temperature arrays have just been updated.
         relative_humidity = calculate_relative_humidity(dew_point_temperature, air_temperature)
      end if

      ! Raise error if neither of the required forcings for the composite heat flux model have been provided
      if (.not. foundtempforcing) then
         call mess(LEVEL_ERROR, &
                   'Missing humidity or dewpoint, airtemperature and cloudiness forcing required by composite heat flux model.')
         success = .false.
      end if

   end subroutine update_temperature_forcings

   !> get_timespace_value_by_name_and_consider_success_value
   subroutine get_timespace_value_by_name_and_consider_success_value(name, time_in_seconds)
      use precision, only: dp

      ! Arguments
      character(*), intent(in) :: name
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      success = success .and. ec_gettimespacevalue(ecInstancePtr, name, time_in_seconds)

   end subroutine get_timespace_value_by_name_and_consider_success_value

   !> get_timespace_value_by_item_and_consider_success_value
   subroutine get_timespace_value_by_item_and_consider_success_value(item, time_in_seconds)
      use precision, only: dp

      ! Arguments
      integer, intent(in) :: item
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      success = success .and. ec_gettimespacevalue(ecInstancePtr, item, irefdate, tzone, tunit, time_in_seconds)

   end subroutine get_timespace_value_by_item_and_consider_success_value

   !> Update the sea-surface-temperature forcing at the requested time.
   subroutine update_sea_surface_temperature(time_in_seconds)
      use precision, only: dp

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      if (item_sea_surface_temperature /= ec_undef_int) then
         call get_timespace_value_by_item_and_consider_success_value( &
            item_sea_surface_temperature, time_in_seconds)
      end if

   end subroutine update_sea_surface_temperature

   !> get_timespace_value_by_item_array_consider_success_value
   subroutine get_timespace_value_by_item_array_consider_success_value(item, array, time_in_seconds)
      use precision, only: dp

      ! Arguments
      integer, intent(in) :: item !< Item for getting values
      real(kind=dp), dimension(:), intent(inout) :: array !< Array that stores the values
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      success = success .and. ec_gettimespacevalue(ecInstancePtr, item, irefdate, tzone, tunit, time_in_seconds, array)

   end subroutine get_timespace_value_by_item_array_consider_success_value

   !> get_timespace_value_by_item_and_array
   subroutine get_timespace_value_by_item_and_array(item, array, time_in_seconds)
      use precision, only: dp

      ! Arguments
      integer, intent(in) :: item !< Item for getting values
      real(kind=dp), dimension(:), intent(inout) :: array !< Array that stores the values
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      success = ec_gettimespacevalue(ecInstancePtr, item, irefdate, tzone, tunit, time_in_seconds, array)

   end subroutine get_timespace_value_by_item_and_array

   !> get_timespace_value_by_item
   subroutine get_timespace_value_by_item(item, time_in_seconds)
      use precision, only: dp

      ! Arguments
      integer, intent(in) :: item !< Item for getting values
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      success = ec_gettimespacevalue(ecInstancePtr, item, irefdate, tzone, tunit, time_in_seconds)

   end subroutine get_timespace_value_by_item

   !> set_wave_parameters
   subroutine set_wave_parameters(initialization)
      use ieee_arithmetic, only: ieee_is_nan
      use m_compute_wave_parameters, only: compute_wave_parameters
      use unstruc_messages, only: callback_msg
      use messagehandling, only: LEVEL_WARN, msgbuf, warn_flush, err_flush
      use fm_external_forcings_utils, only: select_wave_variables_subgroup, fill_open_boundary_cells_with_inner_values

      ! Arguments
      logical, intent(in) :: initialization !< initialization phase

      ! Local variables
      logical :: all_wave_variables !< flag indicating whether _all_ wave variables should be mirrored at the boundary
      integer :: k

      if (jawave == WAVE_SWAN_ONLINE .or. jawave == WAVE_NC_OFFLINE) then

         if (.not. initialization) then
            if (jawave == WAVE_NC_OFFLINE) then
               call set_offline_wave_parameters()
            else
               call set_all_wave_parameters()

               ! NB: choose whether to keep if(.not. initialization) hidden in initialize_wave_parameters or in set_wave_parameters

               if (.not. success) then
                  ! success = .false. : Most commonly, WAVE data has not been written to the com-file yet:
                  ! - Print a warning
                  ! - Continue with the calculation
                  ! - Just try it the next timestep again
                  ! - success must be set to .true., otherwise the calculation is aborted
                  
                  message = dump_ec_message_stack(LEVEL_WARN, callback_msg)
                  success = .true.
               end if
            end if
         end if
         ! Now do the check on success for non-com file situations, and error when variable is missing
         if (.not. success) then
            message = dump_ec_message_stack(LEVEL_WARN, callback_msg)
            write (msgbuf, '(a,i0,a)') 'set_external_forcings:: Offline wave coupling with waveforcing=', waveforcing, '. &
               & Error reading data from nc file.'
            call err_flush() ! ECMessage stack is not very informative
         end if

         if (jawave == WAVE_NC_OFFLINE) then
            ! If wave model and flow model do not cover each other exactly, NaN values can propagate in the flow model.
            ! Correct for this by setting values to zero
            do k = 1, ndx
               if (ieee_is_nan(hwavcom(k)) .or. &
                   ieee_is_nan(twavcom(k)) .or. &
                   ieee_is_nan(phiwav(k)) .or. &
                   ieee_is_nan(sxwav(k)) .or. &
                   ieee_is_nan(sywav(k)) .or. &
                   ieee_is_nan(sbxwav(k)) .or. &
                   ieee_is_nan(sbywav(k)) .or. &
                   ieee_is_nan(distot(k)) .or. &
                   ieee_is_nan(dsurf(k)) .or. &
                   ieee_is_nan(dwcap(k)) .or. &
                   ieee_is_nan(mxwav(k)) .or. &
                   ieee_is_nan(mywav(k)) .or. &
                   hs(k) <= epshu) then
                  sxwav(k) = 0.0_dp
                  sywav(k) = 0.0_dp
                  sbxwav(k) = 0.0_dp
                  sbywav(k) = 0.0_dp
                  distot(k) = 0.0_dp
                  dsurf(k) = 0.0_dp
                  dwcap(k) = 0.0_dp
                  mxwav(k) = 0.0_dp
                  mywav(k) = 0.0_dp
                  phiwav(k) = 270.0_dp
               end if
            end do
            phiwav = convert_wave_direction_from_nautical_to_cartesian(phiwav)
         end if

         ! SWAN data used via module m_waves
         !    Data from FLOW 2 SWAN: s1 (water level), bl (bottom level), ucx (vel. x), ucy (vel. y), FlowElem_xcc, FlowElem_ycc, wx, wy
         !          NOTE: all variables defined @ cell circumcentre of unstructured grid
         !                different from Delft3D. There all variables are defined on the velocity points.
         !    Data from SWAN 2 FLOW:  wavefx, wavefy, hrms (or 0.5*sqrt(2)*hm0), rtp, tp/tps/rtp, phi (= wavedirmean), Uorb, wlen
         !          NOTE:
         !                not necessary are; tmean (Tm01), urms, wavedirpeak
         !
         ! For badly converged SWAN sums, dwcap and dsurf can be NaN. Put these to 0.0_dp,
         ! as they cause saad errors as a result of NaNs in the turbulence model
         if (.not. flow_without_waves) then
            if (allocated(dsurf) .and. allocated(dwcap)) then
               if (any(ieee_is_nan(dsurf)) .or. any(ieee_is_nan(dwcap))) then
                  write (msgbuf, '(a)') 'Surface dissipation fields from SWAN contain NaN values, which have been converted to 0.0_dp. &
                                       & Check the correctness of the wave results before running the coupling.'
                  call warn_flush() ! No error, just warning and continue
                  !
                  where (ieee_is_nan(dsurf))
                     dsurf = 0.0_dp
                  end where
                  !
                  where (ieee_is_nan(dwcap))
                     dwcap = 0.0_dp
                  end where
               end if
            end if

            all_wave_variables = jawave /= WAVE_NC_OFFLINE
            call select_wave_variables_subgroup(all_wave_variables)

            ! In MPI case, partition ghost cells are filled properly already, open boundaries are not
            !
            ! velocity boundaries
            if (nbndu > 0) then
               call fill_open_boundary_cells_with_inner_values(nbndu, kbndu)
            end if
            
            ! waterlevel boundaries
            if (nbndz > 0) then
               call fill_open_boundary_cells_with_inner_values(nbndz, kbndz)
            end if
            
            !  normal-velocity boundaries
            if (nbndn > 0) then
               call fill_open_boundary_cells_with_inner_values(nbndn, kbndn)
            end if
            
            !  tangential-velocity boundaries
            if (nbndt > 0) then
               call fill_open_boundary_cells_with_inner_values(nbndt, kbndt)
            end if
         end if

         if (jawave > NO_WAVES) then
            ! this call  is needed for bedform updates with van Rijn 2007 (cal_bf, cal_ksc below)
            ! These subroutines need uorb, rlabda
            call compute_wave_parameters()
         end if

      end if

   end subroutine set_wave_parameters

   subroutine get_values_and_consider_fww(item)
      ! Arguments
      integer, intent(in) :: item

      success_copy = success
      success = success .and. ecGetValues(ecInstancePtr, item, ecTime)
      if (flow_without_waves) then
         success = success_copy ! used to be jawave=6, but this is only real use case
      end if

   end subroutine get_values_and_consider_fww

   !> set wave parameters for jawave==3 (online wave coupling) and jawave==6 (SWAN data for D-WAQ)
   subroutine set_all_wave_parameters()
      use precice_adapter_facade, only: precice_adapter_is_enabled
      use m_precice_coupling_settings, only: precice_coupling_settings

      ! API-based forcing may have no COM file; field exchange is not implemented yet.
      if (precice_adapter_is_enabled() .and. precice_coupling_settings%skip_wave_com_file) then
         success = .true.
         return
      end if

      ! This part must be skipped during initialization
      if (jawave == WAVE_SWAN_ONLINE) then
         ! Finally the delayed external forcings can be initialized
         success = flow_initwaveforcings_runtime()
      end if

      if (allocated(hwavcom)) then
         success = success .and. ecGetValues(ecInstancePtr, item_hrms, ecTime)
      end if
      if (allocated(twavcom)) then
         success = success .and. ecGetValues(ecInstancePtr, item_tp, ecTime)
      end if
      if (allocated(phiwav)) then
         call get_values_and_consider_fww(item_dir)
      end if
      if (allocated(sxwav)) then
         call get_values_and_consider_fww(item_fx)
      end if
      if (allocated(sywav)) then
         call get_values_and_consider_fww(item_fy)
      end if
      if (allocated(sbxwav)) then
         call get_values_and_consider_fww(item_wsbu)
      end if
      if (allocated(sbywav)) then
         call get_values_and_consider_fww(item_wsbv)
      end if
      if (allocated(mxwav)) then
         call get_values_and_consider_fww(item_mx)
      end if
      if (allocated(mywav)) then
         call get_values_and_consider_fww(item_my)
      end if
      if (allocated(uorbwav)) then
         call get_values_and_consider_fww(item_ubot)
      end if
      if (allocated(dsurf)) then
         call get_values_and_consider_fww(item_dissurf)
      end if
      if (allocated(dwcap)) then
         call get_values_and_consider_fww(item_diswcap)
      end if

   end subroutine set_all_wave_parameters

   !> Read only the offline wave quantities required by the active configuration.
   subroutine set_offline_wave_parameters()
      ! EC owns the raw source fields. Reset only FM-derived fields before
      ! calculating them from the values EC provides.
      hwav(:) = 0.0_dp
      twav(:) = 0.0_dp
      phiwav(:) = 270.0_dp
      sxwav(:) = 0.0_dp
      sywav(:) = 0.0_dp
      sbxwav(:) = 0.0_dp
      sbywav(:) = 0.0_dp
      distot(:) = 0.0_dp
      dsurf(:) = 0.0_dp
      dwcap(:) = 0.0_dp
      mxwav(:) = 0.0_dp
      mywav(:) = 0.0_dp
      uorbwav(:) = 0.0_dp

      call get_required_offline_wave_value(WAVE_INPUT_SIGNIFICANT_HEIGHT, item_hrms)
      call get_required_offline_wave_value(WAVE_INPUT_PERIOD, item_tp)
      call get_required_offline_wave_value(WAVE_INPUT_DIRECTION, item_dir)
      call get_required_offline_wave_value(WAVE_INPUT_FORCE_X, item_fx)
      call get_required_offline_wave_value(WAVE_INPUT_FORCE_Y, item_fy)
      call get_required_offline_wave_value(WAVE_INPUT_DISSIPATION_TOTAL, item_distot)
      call get_required_offline_wave_value(WAVE_INPUT_DISSIPATION_SURFACE, item_dissurf)
      call get_required_offline_wave_value(WAVE_INPUT_DISSIPATION_WHITE_CAPPING, item_diswcap)

   end subroutine set_offline_wave_parameters

   !> Read one required offline wave item, while never passing an undefined item to EC.
   subroutine get_required_offline_wave_value(quantity_flag, item)
      ! Arguments
      integer, intent(in) :: quantity_flag
      integer, intent(in) :: item

      if (.not. wave_input_is_required(offline_wave_input_requirements, quantity_flag)) then
         return
      end if

      if (item == ec_undef_int) then
         success = .false.
         return
      end if

      success = success .and. ecGetValues(ecInstancePtr, item, ecTime)

   end subroutine get_required_offline_wave_value

   !> convert wave direction [degrees] from nautical to cartesian meteorological convention
   elemental function convert_wave_direction_from_nautical_to_cartesian(nautical_wave_direction) result(cartesian_wave_direction)
      use precision, only: dp

      ! Arguments
      real(kind=dp), intent(in) :: nautical_wave_direction !< wave direction [degrees] in nautical  convention
      real(kind=dp) :: cartesian_wave_direction !< wave direction [degrees] in cartesian convention

      ! Local variables 
      real(kind=dp), parameter :: MAX_RANGE_IN_DEGREES = 360.0_dp
      real(kind=dp), parameter :: CONVERSION_PARAMETER_IN_DEGREES = 270.0_dp

      cartesian_wave_direction = modulo(CONVERSION_PARAMETER_IN_DEGREES - nautical_wave_direction, MAX_RANGE_IN_DEGREES)

   end function convert_wave_direction_from_nautical_to_cartesian

   !> retrieve icecover
   subroutine retrieve_icecover(time_in_seconds)
      use precision, only: dp, fp
      use m_fm_icecover, only: ja_icecover, ice_area_fraction, ice_thickness, ICECOVER_EXT

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      if (ja_icecover == ICECOVER_EXT) then
         ice_area_fraction = 0.0_fp
         ice_thickness = 0.0_fp
         if (item_sea_ice_area_fraction /= ec_undef_int) then
            call get_timespace_value_by_item_and_consider_success_value(item_sea_ice_area_fraction, time_in_seconds)
         end if
         if (item_sea_ice_thickness /= ec_undef_int) then
            call get_timespace_value_by_item_and_consider_success_value(item_sea_ice_thickness, time_in_seconds)
         end if
      end if

   end subroutine retrieve_icecover

   !> retrieve_rainfall
   subroutine retrieve_rainfall(time_in_seconds)
      use precision, only: dp

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      ! Retrieve rainfall for ext-file quantity 'rainfall'.
      if (jarain > 0) then
         if (item_rainfall /= ec_undef_int) then
            success = success .and. ec_gettimespacevalue(ecInstancePtr, 'rainfall', time_in_seconds)
         end if
         if (item_rainfall_rate /= ec_undef_int) then
            success = success .and. ec_gettimespacevalue(ecInstancePtr, 'rainfall_rate', time_in_seconds)
         end if
      end if

   end subroutine retrieve_rainfall

   !> update_network_data
   subroutine update_network_data(time_in_seconds)
      use precision, only: dp

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      ! Local variables
      logical :: success_previous

      success_previous = success

      if (network%sts%numPumps > 0) then
         call get_timespace_value_by_item(item_pump_capacity, time_in_seconds)
      end if

      if (network%sts%numCulverts > 0) then
         call get_timespace_value_by_item(item_culvert_valveOpeningHeight, time_in_seconds)
      end if

      if (network%sts%numWeirs > 0) then
         call get_timespace_value_by_item(item_weir_crestLevel, time_in_seconds)
      end if

      if (network%sts%numOrifices > 0) then
         call get_timespace_value_by_item(item_orifice_crestLevel, time_in_seconds)
         call get_timespace_value_by_item(item_orifice_gateLowerEdgeLevel, time_in_seconds)
      end if

      if (network%sts%numGates > 0) then
         call get_timespace_value_by_item(item_gate_crestLevel, time_in_seconds)
         call get_timespace_value_by_item(item_gate_gateLowerEdgeLevel, time_in_seconds)
         call get_timespace_value_by_item(item_gate_gateHeight, time_in_seconds)
         call get_timespace_value_by_item(item_gate_gateOpeningWidth, time_in_seconds)
      end if

      if (network%sts%numGeneralStructures > 0) then
         call get_timespace_value_by_item(item_general_structure_crestLevel, time_in_seconds)
         call get_timespace_value_by_item(item_general_structure_gateLowerEdgeLevel, time_in_seconds)
         call get_timespace_value_by_item(item_general_structure_gateHeight, time_in_seconds)
         call get_timespace_value_by_item(item_general_structure_crestWidth, time_in_seconds)
         call get_timespace_value_by_item(item_general_structure_gateOpeningWidth, time_in_seconds)
      end if

      if (network%sts%numDambreaks > 0) then
         success_previous = success
         call get_timespace_value_by_item(item_dambreak_crestlevel, time_in_seconds)
         call get_timespace_value_by_item(item_dambreak_breachwidth, time_in_seconds)
         ! NOTE: we intentionally ignore failures from the calls above because:
         ! - a typical failure can come from the EC module when the dam is not yet breached:
         !   "Requested time precedes current forcing EC-timelevel" (i.e. no breach width has been defined yet)
         ! - When the dam is not yet breached, it will keep its initial width of 0, so it is safe to ignore this error
         ! - since all dambreaks are together under a single multiple_uni item, each with possibly different breach times,
         !   it is not possible to only call get_timespace_value_by_item for the breached dams, so we have to call it
         !   for all of them and ignore the error for the unbreached ones.
         success = success_previous
      end if

   end subroutine update_network_data

   !> update_subsidence_and_uplift_data
   subroutine update_subsidence_and_uplift_data(time_in_seconds)
      use precision, only: dp

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      if (.not. sdu_first) then
         ! preserve the previous 'bedrock_surface_elevation' for computing the subsidence/uplift rate
         subsupl_tp = subsupl
      end if

      if (item_subsiduplift /= ec_undef_int) then
         success = success .and. ec_gettimespacevalue(ecInstancePtr, 'bedrock_surface_elevation', time_in_seconds)
      end if

      if (sdu_first) then
         ! preserve the first 'bedrock_surface_elevation' field as the initial field
         subsupl_tp = subsupl
         subsupl_t0 = subsupl
         sdu_first = .false.
      end if

   end subroutine update_subsidence_and_uplift_data

   !> prepare_air_pressure_temperature_dew_point_temperature
   subroutine prepare_air_pressure_temperature_dew_point_temperature(time_in_seconds)
      use m_meteo, only: item_apwxwy_p, item_airpressure, item_hac_air_temperature, item_hacs_air_temperature, &
         item_dac_air_temperature, item_dacs_air_temperature, item_air_temperature, item_dac_dew_point_temperature, &
         item_dacs_dew_point_temperature, item_dew_point_temperature

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Time in seconds

      ! air pressure items
      call get_timespace_value_by_item_and_consider_success_value(item_apwxwy_p, time_in_seconds)
      call get_timespace_value_by_item_and_consider_success_value(item_airpressure, time_in_seconds)

      ! air temperature items
      call get_timespace_value_by_item_and_consider_success_value(item_hac_air_temperature, time_in_seconds)
      call get_timespace_value_by_item_and_consider_success_value(item_hacs_air_temperature, time_in_seconds)
      call get_timespace_value_by_item_and_consider_success_value(item_dac_air_temperature, time_in_seconds)
      call get_timespace_value_by_item_and_consider_success_value(item_dacs_air_temperature, time_in_seconds)
      call get_timespace_value_by_item_and_consider_success_value(item_air_temperature, time_in_seconds)

      ! dew point temperature items
      call get_timespace_value_by_item_and_consider_success_value(item_dac_dew_point_temperature, time_in_seconds)
      call get_timespace_value_by_item_and_consider_success_value(item_dacs_dew_point_temperature, time_in_seconds)
      call get_timespace_value_by_item_and_consider_success_value(item_dew_point_temperature, time_in_seconds)
      
   end subroutine prepare_air_pressure_temperature_dew_point_temperature

   !> Update the registered pseudo-pressure and water-level corrections independently of wind forcing.
   subroutine update_pseudo_pressure_and_water_level_correction(time_in_seconds, iresult)
      use precision, only: dp
      use m_meteo, only: item_pseudo_air_pressure, item_water_level_correction
      use fm_external_forcings_utils, only: print_error_message

      real(dp), intent(in) :: time_in_seconds !< Time to evaluate the corrections, in seconds.
      integer, intent(out) :: iresult !< Error status, DFM_NOERR on success.

      integer, dimension(2) :: item_ids
      integer :: i

      iresult = DFM_NOERR
      item_ids = [item_pseudo_air_pressure, item_water_level_correction]
      do i = 1, size(item_ids)
         if (item_ids(i) == ec_undef_int) then
            cycle
         end if
         if (.not. ec_gettimespacevalue(ecInstancePtr, item_ids(i), irefdate, tzone, tunit, time_in_seconds)) then
            iresult = DFM_EXTFORCERROR
            call print_error_message(time_in_seconds)
            return
         end if
      end do
   end subroutine update_pseudo_pressure_and_water_level_correction

   !> Update wind and ordinary atmospheric pressure when configured.
   subroutine prepare_wind(time_in_seconds, iresult)
      use m_wind, only: jawind, air_pressure_available
      use dfm_error, only: DFM_NOERR

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Current time when getting and applying winds
      integer, intent(out) :: iresult !< Error indicator

      if (jawind == 1 .or. air_pressure_available) then
         call prepare_wind_model_data(time_in_seconds, iresult)
         if (iresult /= DFM_NOERR) then
            return
         end if
      end if
      iresult = DFM_NOERR
   end subroutine prepare_wind

   !> prepare_wind_model_data
   subroutine prepare_wind_model_data(time_in_seconds, iresult)
      use m_wind
      use m_flowparameters, only: jawave, flow_without_waves, EPS10
      use m_flow, only: wind_speed_factor
      use m_meteo
      use m_flowgeom, only: ln, lnx, ndx
      use precision_basics
      use m_physcoef, only: BACKGROUND_AIR_PRESSURE
      use dfm_error
      use m_tauwavefetch, only: tauwavefetch
      use fm_external_forcings_utils, only: print_error_message

      ! Arguments
      real(kind=dp), intent(in) :: time_in_seconds !< Current time when setting wind data
      integer, intent(out) :: iresult !< Error indicator

      ! Local variables
      integer :: ec_item_id
      integer :: first
      integer :: last
      integer :: link
      integer :: i
      integer :: k
      logical :: first_time_wind

      wx = 0.0_dp
      wy = 0.0_dp
      wdsu_x = 0.0_dp
      wdsu_y = 0.0_dp

      if (allocated(ec_pwxwy_c) .or. allocated(ec_charnock)) then
         wcharnock%values = 0.0_dp
      end if

      call initialize_array_with_zero(ec_pwxwy_x)
      call initialize_array_with_zero(ec_pwxwy_y)

      first_time_wind = (id_last_wind < 0)
      if (first_time_wind) then
         first = 1
         last = get_ec_number_of_items()
      else
         first = id_first_wind
         last = id_last_wind
      end if

      do i = first, last
         ec_item_id = get_ec_item_id(i)
         ! Retrieve wind's x- and y-component for ext-file quantity 'windxy'.
         if (ec_item_id == item_windxy_x .and. item_windxy_y /= ec_undef_int) then
            call get_timespace_value_by_item(item_windxy_x)
            ! Retrieve stress's x- and y-component for ext-file quantity 'stressxy'.
         elseif (ec_item_id == item_stressxy_x .and. item_stressxy_y /= ec_undef_int) then
            call get_timespace_value_by_item(item_stressxy_x)
            ! Retrieve wind's p-, x- and y-component for ext-file quantity 'airpressure_windx_windy'.
         else if (ec_item_id == item_apwxwy_p .and. item_apwxwy_x /= ec_undef_int .and. item_apwxwy_y /= ec_undef_int) then
            if (item_apwxwy_c /= ec_undef_int) then
               call get_timespace_value_by_name('airpressure_windx_windy_charnock')
            else
               call get_timespace_value_by_name('airpressure_windx_windy')
            end if
            ! Retrieve wind's charnock-component for ext-file quantity 'charnock'.
         else if (ec_item_id == item_charnock) then
            call get_timespace_value_by_item(item_charnock)
            ! Retrieve wind's x-component for ext-file quantity 'windx'.
         else if (ec_item_id == item_windx) then
            call get_timespace_value_by_item(item_windx)
            ! Retrieve wind's y-component for ext-file quantity 'windy'.
         else if (ec_item_id == item_windy) then
            call get_timespace_value_by_item(item_windy)
            ! Retrieve stress's x-component for ext-file quantity 'stressx'.
         else if (ec_item_id == item_stressx) then
            call get_timespace_value_by_item(item_stressx)
            ! Retrieve stress's y-component for ext-file quantity 'stressy'.
         else if (ec_item_id == item_stressy) then
            call get_timespace_value_by_item(item_stressy)
            ! Retrieve wind's p-component for ext-file quantity 'airpressure'.
         else if (ec_item_id == item_airpressure) then
            call get_timespace_value_by_item(item_airpressure)
         else
            cycle ! avoid updating id_first_wind and id_last_wind
         end if

         if (.not. success) then
            iresult = DFM_EXTFORCERROR
            call print_error_message(time_in_seconds)
            return
         end if
         if (first_time_wind) then
            id_first_wind = min(i, id_first_wind)
            id_last_wind = max(i, id_last_wind)
         end if
      end do

      if (jawindstressgiven > 0) then
         if (item_stressx /= ec_undef_int .and. item_stressy /= ec_undef_int) then
            call get_timespace_value_by_item_and_array(item_stressx, wdsu_x)
            call get_timespace_value_by_item_and_array(item_stressy, wdsu_y)
         else if (item_stressxy_x /= ec_undef_int .and. item_stressxy_y /= ec_undef_int) then
            call get_timespace_value_by_item_and_array(item_stressxy_x, wdsu_x)
            call get_timespace_value_by_item_and_array(item_stressxy_y, wdsu_y)
         end if
      end if

      if (allocated(ec_pwxwy_x) .and. allocated(ec_pwxwy_y)) then

         if (jawindstressgiven == 1) then
            call perform_additional_spatial_interpolation(wdsu_x, wdsu_y)
         else
            call perform_additional_spatial_interpolation(wx, wy)
         end if

         if (allocated(ec_pwxwy_c)) then
            do link = 1, lnx
               wcharnock%values(link) = wcharnock%values(link) + 0.5_dp * (ec_pwxwy_c(ln(1, link)) + ec_pwxwy_c(ln(2, link)))
            end do
         end if

      end if

      if (allocated(ec_charnock)) then
         do link = 1, lnx
            wcharnock%values(link) = wcharnock%values(link) + 0.5_dp * (ec_charnock(ln(1, link)) + ec_charnock(ln(2, link)))
         end do
      end if

      if (ja_wind_speed_factor > 0) then
         do link = 1, lnx
            if (wind_speed_factor(link) /= dmiss) then
               wx(link) = wx(link) * wind_speed_factor(link)
               wy(link) = wy(link) * wind_speed_factor(link)
            end if
         end do
      end if

      if (item_airpressure /= ec_undef_int) then
         do k = 1, ndx
            if (comparereal(air_pressure(k), dmiss, EPS10) == 0) then
               air_pressure(k) = BACKGROUND_AIR_PRESSURE
            end if
         end do
      end if

      if ((jawave == WAVE_FETCH_HURDLE .or. jawave == WAVE_FETCH_YOUNG) .and. .not. flow_without_waves) then
         call tauwavefetch(time_in_seconds)
      end if

      iresult = DFM_NOERR
   contains

      !> get_ec_item_id
      integer function get_ec_item_id(index)
         ! Arguments
         integer, intent(in) :: index !< Input index

         get_ec_item_id = ecInstancePtr%ecItemsPtr(index)%ptr%id

      end function get_ec_item_id

      !> ec_number_of_items
      integer function get_ec_number_of_items()

         get_ec_number_of_items = ecInstancePtr%nItems

      end function get_ec_number_of_items

      !> get_timespace_value_by_name
      subroutine get_timespace_value_by_name(name)
         ! Arguments
         character(*), intent(in) :: name !< Input name

         success = ec_gettimespacevalue(ecInstancePtr, name, time_in_seconds)

      end subroutine get_timespace_value_by_name

      !> get_timespace_value_by_item_and_array
      subroutine get_timespace_value_by_item_and_array(item, array)
         use m_flowtimes, only: irefdate, tzone, tunit

         ! Arguments
         integer, intent(in) :: item !< Input item
         real(kind=dp), dimension(:), intent(inout) :: array !< Array that stores the obatained values

         success = ec_gettimespacevalue(ecInstancePtr, item, irefdate, tzone, tunit, time_in_seconds, array)

      end subroutine get_timespace_value_by_item_and_array

      !> perform_additional_spatial_interpolation, the size of array_x and array_y is lnx.
      subroutine perform_additional_spatial_interpolation(array_x, array_y)
         ! Arguments
         real(kind=dp), dimension(:), intent(inout) :: array_x !< Array of X-components for interpolation
         real(kind=dp), dimension(:), intent(inout) :: array_y !< Array of Y-components for interpolation

         do link = 1, lnx
            array_x(link) = array_x(link) + 0.5_dp * (ec_pwxwy_x(ln(1, link)) + ec_pwxwy_x(ln(2, link)))
            array_y(link) = array_y(link) + 0.5_dp * (ec_pwxwy_y(ln(1, link)) + ec_pwxwy_y(ln(2, link)))
         end do

      end subroutine perform_additional_spatial_interpolation

      !> get_timespace_value_by_item
      subroutine get_timespace_value_by_item(item)
         use m_flowtimes, only: irefdate, tzone, tunit

         ! Arguments
         integer, intent(in) :: item !< Input item

         success = ec_gettimespacevalue(ecInstancePtr, item, irefdate, tzone, tunit, time_in_seconds)

      end subroutine get_timespace_value_by_item

      !> initialize_array_with_zero
      subroutine initialize_array_with_zero(array)
         ! Arguments
         real(kind=dp), dimension(:), allocatable, intent(inout) :: array !< Array that will be initialized

         if (allocated(array)) then
            array(:) = 0.0_dp
         end if

      end subroutine initialize_array_with_zero

   end subroutine prepare_wind_model_data

   !> Gets windstress (and air pressure) from input files, and sets the windstress
   subroutine calculate_wind_stresses(iresult)
      use m_setwindstress, only: setwindstress
      use m_wind, only: jawind
      use dfm_error, only: DFM_NOERR

      ! Arguments
      integer, intent(out) :: iresult !< Error indicator

      if (jawind > 0) then
         call setwindstress()
      end if

      iresult = DFM_NOERR

   end subroutine calculate_wind_stresses

end module fm_external_forcings_update
