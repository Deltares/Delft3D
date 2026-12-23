!> Model-wide preCICE coupling settings, resolved from the command line before the model is initialized.
module m_precice_coupling_settings
   implicit none(type, external)

   private
   public :: precice_coupling_settings_t, precice_coupling_settings, resolve_precice_coupling

   !> Capabilities selected at configuration time; no field exchange is enabled by default.
   type :: precice_coupling_settings_t
      logical :: write_2d_flow = .false. !< Publish water level and bed level.
      logical :: write_wave_2d_flow = .false. !< Publish 2D flow and environmental fields for wave coupling.
      logical :: write_3d_flow = .false. !< Publish 3D flow fields and constituents.
      logical :: read_sources_sinks = .false. !< Receive and install source/sink forcing.
      logical :: skip_wave_com_file = .false. !< Bypass COM-file input for API-based wave coupling.
   end type precice_coupling_settings_t

   type(precice_coupling_settings_t) :: precice_coupling_settings !< Resolved model coupling configuration.

contains

   !> Resolve a coupling selection into participant-independent capabilities.
   !! Settings are left untouched if the selection is not supported.
   subroutine resolve_precice_coupling(coupling, settings, success)
      use MessageHandling, only: mess, LEVEL_ERROR

      character(len=*), intent(in) :: coupling !< Coupled participant: none, c-sumo or d-waves.
      type(precice_coupling_settings_t), intent(inout) :: settings !< Resolved capabilities.
      logical, intent(out) :: success !< Whether the selected coupling is supported.
      type(precice_coupling_settings_t) :: resolved

      success = .false.
      select case (coupling)
      case ('none')
      case ('c-sumo')
         resolved%write_2d_flow = .true.
         resolved%write_3d_flow = .true.
         resolved%read_sources_sinks = .true.
      case ('d-waves')
         resolved%write_wave_2d_flow = .false. !< Needs read calls on D-Waves before it can be set true
         resolved%skip_wave_com_file = .true.
      case default
         call mess(LEVEL_ERROR, 'Unsupported preCICE coupling: "'//trim(coupling)//'". Expected none, c-sumo or d-waves.')
         return
      end select

      settings = resolved
      success = .true.
   end subroutine resolve_precice_coupling

end module m_precice_coupling_settings
