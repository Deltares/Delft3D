module m_rdmorlyr
!----- GPL ---------------------------------------------------------------------
!
!  Copyright (C)  Stichting Deltares, 2011-2026.
!
!  This program is free software: you can redistribute it and/or modify
!  it under the terms of the GNU General Public License as published by
!  the Free Software Foundation version 3.
!
!  This program is distributed in the hope that it will be useful,
!  but WITHOUT ANY WARRANTY; without even the implied warranty of
!  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!  GNU General Public License for more details.
!
!  You should have received a copy of the GNU General Public License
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
!
!
!-------------------------------------------------------------------------------
   use m_depfil_stm
   use message_module, only: write_error, write_warning, FILE_NOT_FOUND, FILE_READ_ERROR, PREMATURE_EOF
   use MessageHandling, only: mess, LEVEL_ERROR

contains

   subroutine rdmorlyr(lundia, error, filmor, &
                     & nmaxus, nto, lfbedfrm, nambnd, version, &
                     & lsedtot, namsed, morpar, morlyr, sedpar, &
                     & mor_ptr, griddim, ag)
!!--description-----------------------------------------------------------------
!
! Reads attribute file for 3D morphology computation
!
!!--declarations----------------------------------------------------------------
      use precision
      use bedcomposition_module
      use properties
      use table_handles
      use morphology_data_module
      use string_module
      use grid_dimens_module, only: griddimtype
      use dfparall, only: parll
      use m_scannr, only: scannr
      !
      implicit none
!
! Arguments
!
      integer, intent(in) :: lsedtot !< Description and declaration in esm_alloc_int.f90
      integer :: lundia !< Description and declaration in inout.igs
      integer, intent(in) :: nmaxus
      integer, intent(in) :: nto
      integer, intent(in) :: version
      logical, intent(in) :: lfbedfrm
      logical, intent(out) :: error
      character(*) :: filmor
      character(20), dimension(nto) :: nambnd !< Description and declaration in esm_alloc_char.f90
      character(20), dimension(lsedtot) :: namsed !< Names of all sediment fractions
      type(morpar_type), pointer :: morpar
      type(sedpar_type), pointer :: sedpar
      type(bedcomp_data), pointer :: morlyr
      type(griddimtype), target, intent(in) :: griddim
      type(tree_data), pointer :: mor_ptr
      real(fp), intent(in) :: ag !< gravitational acceleration (m/s^2) coming from the main program
!
! Local variables
!
      real(fp) :: rmissval
      real(fp) :: temp
      real(fp) :: thunlyr
      integer :: i
      integer :: it
      integer :: istat
      integer :: j
      integer :: l
      integer :: mxnulyr
      integer :: nval
      character(11) :: fmttmp !< Format file ('formatted  ')
      character(20) :: parname
      character(45) :: txtput1
      character(20) :: txtput2
      character(40) :: txtput3
      character(80) :: bndname
      character(256) :: errmsg
      character(999) :: plyrstr
      character(:), allocatable :: filename
      logical :: ex
      logical :: found
      logical :: is_float
      type(tree_data), pointer :: morbound_ptr
      character(MAXTABLECLENGTH), dimension(:), allocatable :: parnames
      !
      ! HANNEKE: morlyr settings
      !
      logical, pointer :: crslyr
      real(fp), pointer :: a_max
      real(fp), pointer :: sinkfrac_max
      real(fp), pointer :: asfm
      real(fp), pointer :: bsfm
      real(fp), pointer :: sigma_sfm
      integer, pointer :: imobility
      integer, pointer :: ihidexptrcrs
      real(fp), dimension(:), pointer :: thclyr
      !
      logical, pointer :: exchlyr
      logical, pointer :: track_shortage
      real(fp), pointer :: bedcomp_ag
      real(fp), pointer :: bed
      real(fp), pointer :: minmass
      real(fp), pointer :: theulyr
      real(fp), pointer :: thlalyr
      real(fp), dimension(:), pointer :: zdiff
      integer, pointer :: iconsolidate
      integer, pointer :: idiffusion
      integer, pointer :: ifractions
      integer, pointer :: active_layer_diffusion
      integer, pointer :: active_layer_to_substrate_flux
      integer, pointer :: iporosity
      integer, pointer :: iunderlyr
      integer, pointer :: maxwarn
      integer, pointer :: ndiff
      integer, pointer :: neulyr
      integer, pointer :: nmlb
      integer, pointer :: nmub
      integer, pointer :: nfrac
      integer, pointer :: nlalyr
      integer, pointer :: nconlyr
      integer, pointer :: updtoplyr
      integer, pointer :: updbaselyr
      type(cmpbndtype), dimension(:), pointer :: cmpbnd
      real(fp), parameter :: EPS=0.000000001_fp !used is `comparereal`

      real(fp), dimension(:), pointer :: plyrthk
      real(fp) :: plyrthksum

      integer :: nxxuser
      integer, dimension(:), allocatable :: itype
      integer, dimension(:), allocatable :: ifield
      integer, dimension(:), allocatable :: lenchr
      real(fp), dimension(:), allocatable :: rfield
      character(10), dimension(:), allocatable :: cfield
      integer, parameter :: maxfld = 20
      integer :: lenc
      integer :: idummy

      allocate(itype  (maxfld))
      allocate(ifield (maxfld))
      allocate(lenchr (maxfld))
      allocate(rfield (maxfld))
      allocate(cfield (maxfld))
!
!! executable statements -------------------------------------------------------
!
      rfield        = -999.0_fp
      nxxuser       = 0
      istat = bedcomp_getpointer_integer(morlyr, 'IUnderLyr', iunderlyr)
      if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'gravity', bedcomp_ag)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'IFractions', ifractions)
      if (istat == 0) istat = bedcomp_getpointer_logical(morlyr, 'CrsLyr', crslyr)
      if (istat == 0) istat = bedcomp_getpointer_logical(morlyr, 'ExchLyr', exchlyr)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'NLaLyr', nlalyr)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'NEuLyr', neulyr)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'NConLyr', nconlyr)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'NFrac', nfrac)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'nmLb', nmlb)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'nmUb', nmub)
      if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'ThEuLyr', theulyr)
      if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'ThLaLyr', thlalyr)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'UpdTopLyr' , updtoplyr)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'UpdBaseLyr', updbaselyr)
      if (istat == 0) istat = bedcomp_getpointer_logical(morlyr, 'mass_shortage_track', track_shortage)
      if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'mass_shortage_thresh', minmass)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'mass_shortage_max_num_warnings', maxwarn)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'IConsolidate', iconsolidate)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'IPorosity', iporosity)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'Ndiff', ndiff)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'IDiffusion', idiffusion)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'active_layer_diffusion', active_layer_diffusion)
      if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'active_layer_to_substrate_flux', active_layer_to_substrate_flux)
      if (istat /= 0) then
         errmsg = 'Memory problem in RDMORLYR'
         call write_error(errmsg, unit=lundia)
         error = .true.
         return
      end if
      !
      nmlb = griddim%nmlb
      nmub = griddim%nmub
      nfrac = lsedtot
      !
      bedcomp_ag = ag
      error = .false.
      rmissval = -999.0_fp
      fmttmp = 'formatted'

      !
      ! allocate memory for boundary conditions. This needs to be done always.
      !
      istat = 0
      allocate (morpar%cmpbnd(nto), stat=istat)
      if (istat == 0) allocate (parnames(2 * lsedtot), stat=istat)
      !
      if (istat /= 0) then
         errmsg = 'RDMORLYR: memory alloc error'
         call write_error(errmsg, unit=lundia)
         error = .true.
         return
      end if

      cmpbnd => morpar%cmpbnd
      do j = 1, nto
         cmpbnd(j)%icond = 1
         cmpbnd(j)%ibcmt = 0
      end do

      !
      ! return if input file is too old, otherwise get
      ! the data tree read from the input file
      !
      if (version < 2) then
         if (allocmorlyr(morlyr) /= 0) then
            errmsg = 'RDMORLYR: memory alloc error'
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         call set_sediment_properties_for_the_morphological_layers(iporosity, morlyr, sedpar)
         return
      end if

      write (lundia, '(a)') '*** Start  of underlayer input'
      !
      ! underlayer bookkeeping mechanism
      !
      call prop_get(mor_ptr, 'Underlayer', 'IUnderLyr', iunderlyr)
      if (iunderlyr < BED_MIXED .or. iunderlyr > BED_LAYERED) then
         errmsg = 'IUnderLyr should be 1 or 2 in '//trim(filmor)
         call write_error(errmsg, unit=lundia)
         error = .true.
         return
      end if
      txtput1 = 'Underlayer mechanism'
      write (lundia, '(2a,i20)') txtput1, ':', iunderlyr
      call prop_get(mor_ptr, 'Underlayer', 'ALSflux', active_layer_to_substrate_flux)
      select case (active_layer_to_substrate_flux)
      case (ACTIVE_LAYER_TO_SUBSTRATE_FLUX_UNIFORM)
         txtput1 = 'Active-layer substrate flux'
         txtput2 = 'Uniform'
      case (ACTIVE_LAYER_TO_SUBSTRATE_FLUX_IMMOBILE_FIRST)
         txtput1 = 'Active-layer substrate flux'
         txtput2 = 'Immobile first'
      case default
         errmsg = 'ALSflux should be 1 (Uniform) or 2 (Immobile first) in '//trim(filmor)
         call write_error(errmsg, unit=lundia)
         error = .true.
         return
      end select
      write (lundia, '(3a)') txtput1, ':', txtput2
      if (active_layer_to_substrate_flux == ACTIVE_LAYER_TO_SUBSTRATE_FLUX_IMMOBILE_FIRST .and. &
          & iunderlyr /= BED_LAYERED) then
         errmsg = 'ALSflux=2 (Immobile first) requires IUnderLyr=2 in '//trim(filmor)
         call write_error(errmsg, unit=lundia)
         error = .true.
         return
      end if
      !
      call set_default_fractions(morlyr)
      call prop_get(mor_ptr, 'Underlayer', 'IFractions', ifractions)
      if (ifractions < FRAC_MASS .or. ifractions > FRAC_VOLUME) then
         errmsg = 'IFractions should be 1 or 2 in ' // trim(filmor)
         call write_error(errmsg, unit=lundia)
         error = .true.
         return
      endif
      !
      ! underlayer mechanism parameters
      !
      select case (iunderlyr)
      case (BED_LAYERED)
         !
         ! flag for coarse layer
         !
         call prop_get(mor_ptr, 'Underlayer', 'CrsLyr', crslyr)
         txtput1 = 'Coarse layer'
         if (crslyr) then
            txtput2 = '                 YES'
         else
            txtput2 = '                  NO'
         end if
         write (lundia, '(3a)') txtput1, ':', txtput2
         !
         if (active_layer_to_substrate_flux == ACTIVE_LAYER_TO_SUBSTRATE_FLUX_IMMOBILE_FIRST .and. crslyr) then
            errmsg = 'ALSflux=2 (Immobile first) cannot be used with CrsLyr in '//trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         !
         if (crslyr) then
            if (.not. lfbedfrm) then
               errmsg = 'Coarse layer functionality requires bed forms to be activated'
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end if
         end if
         !
         ! flag for exchange layer
         !
         call prop_get(mor_ptr, 'Underlayer', 'ExchLyr', exchlyr)
         txtput1 = 'Exchange layer'
         if (exchlyr) then
            txtput2 = '                 YES'
         else
            txtput2 = '                  NO'
         end if
         write (lundia, '(3a)') txtput1, ':', txtput2
         !
         call prop_get(mor_ptr, 'Underlayer', 'cmet', iconsolidate) ! old keyword
         call prop_get(mor_ptr, 'Underlayer', 'IConsolidate', iconsolidate)
         txtput1 = 'Consolidation'
         select case (iconsolidate)
         case (CONSOL_NONE)
            txtput2 = '                  NO'
         case (CONSOL_GIBSON)
            txtput2 = '   Full Gibson model'
         case (CONSOL_DECON)
            txtput2 = ' Dynamic Equilibrium' ! Dynamic Equilibrium CONsolidation (DECON)
                                             ! Quasi-Equilibrium Model for Consolidation in Low-SPM Environments
         case (CONSOL_TERZAGHI)
            txtput2 = '      Simple Loading'
         case (CONSOL_TERZ_PEAT)
            txtput2 = ' Simple Loading+Peat'
            iconsolidate = CONSOL_TERZAGHI
            morlyr%settings%include_peat = .true.
         case default
            write(lundia, '(A,I0,A)') 'Unknown value (',iconsolidate,') specified for IConsolidate. Value ignored.'
            txtput2 = '                  NO'
            iconsolidate = CONSOL_NONE
         end select
         write (lundia, '(3a)') txtput1, ':', txtput2
         !
         if (crslyr .and. iconsolidate /= CONSOL_NONE) then
            errmsg = 'Coarse layer functionality cannot be used together with consolidation in '//trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         endif
         !
         idummy = -999
         call prop_get(mor_ptr, 'Consolidate', 'iero', idummy)
         call prop_get(mor_ptr, 'Consolidate', 'ierosion', idummy)
         if (idummy /= -999) then
             write(lundia, '(A)') 'IErosion flags should be specified in UnderLayer block instead of Consolidate block.'
         end if
         !
         call prop_get(mor_ptr, 'Underlayer' , 'IErosion', morlyr%settings%ierosion)
         txtput1 = 'Erosion formulation'
         select case (morlyr%settings%ierosion)
         case (EROS_CONST)
            txtput2 = '      User specified'
         case (EROS_WHITEHOUSE)
            txtput2 = '   Whitehouse (2001)'
         case (EROS_LE_HIR)
            txtput2 = '       Le Hir (2011)'
         case (EROS_ALONSO)
            txtput2 = '       Alonso (2021)'
         case (EROS_WINTERWERP)
            txtput2 = '   Winterwerp (2013)'
         case (EROS_MUSA)
            txtput2 = '         MUSA (2023)'
         case (EROS_VAN_MAREN)
            txtput2 = '    Van Maren (2027)'
         end select
         write (lundia, '(3a)') txtput1, ':', txtput2
         !
         if (morlyr%settings%ierosion > EROS_CONST) then
            call rderosion(lundia, mor_ptr, morlyr%settings%ierosion, morlyr%settings%erosion)
         endif
         !
         if (morlyr%settings%ierosion == EROS_VAN_MAREN) then
            if (morlyr%settings%erosion%rho_max <= morlyr%settings%erosion%rho_min) then
               errmsg = 'rho_max should be larger than rho_min for the van Maren erosion formulation in '//trim(filmor)
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end if
            if (morlyr%settings%erosion%psand_crit <= 0.0_fp) then
               errmsg = 'psand_crit should be larger than 0 for the van Maren erosion formulation in '//trim(filmor)
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end if
         end if
         !
         call prop_get(mor_ptr, 'Underlayer', 'IPorosity', iporosity)
         if (iconsolidate /= CONSOL_NONE .and. iporosity == POROS_IN_DENSITY) then
            iporosity = POROS_SVFRAC0SM
         endif
         txtput1 = 'Porosity'
         select case (iporosity)
         case (POROS_IN_DENSITY, POROS_CDRYB)
            txtput2 = '      Based on CDRYB'
         case (POROS_FRINGS)
            txtput2 = '              Linear'
         case (POROS_WELTJE)
            txtput2 = '          Non-linear'
         case (POROS_SVFRAC0)
            txtput2 = '            Constant'
         case (POROS_SVFRAC0SM)
            txtput2 = '      Weight Average'
         case default
            errmsg = 'Invalid porosity option specified in '//trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end select
         write (lundia, '(3a)') txtput1, ':', txtput2
         !
         nlalyr = 0
         neulyr = 0
         nconlyr = 0
         call prop_get(mor_ptr, 'Underlayer', 'NLaLyr', nlalyr)
         if (nlalyr < 0) then
            errmsg = 'Number of Lagrangian under layers should be 0 or more in '//trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         call prop_get(mor_ptr, 'Underlayer', 'NEuLyr', neulyr)
         if (neulyr < 0) then
            errmsg = 'Number of Eulerian under layers should be 0 or more in '//trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         !
         mxnulyr = nlalyr + neulyr
         call prop_get(mor_ptr, 'Underlayer', 'MxNULyr', mxnulyr)
         if (mxnulyr < 0) then
            errmsg = 'Maximum number of under layers should be 0 or more in '//trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         if (mxnulyr /= nlalyr + neulyr) then
            nlalyr = -999
            neulyr = -999
            call prop_get(mor_ptr, 'Underlayer', 'NLaLyr', nlalyr)
            call prop_get(mor_ptr, 'Underlayer', 'NEuLyr', neulyr)
            if (nlalyr < 0 .and. neulyr < 0) then
               !
               ! neither NLaLyr nor NEuLyr specified
               !
               nlalyr = 0
               neulyr = mxnulyr
            elseif (nlalyr >= 0 .and. neulyr >= 0) then
               !
               ! mismatch: error
               !
               errmsg = 'Remove MxNULyr or set MxNULyr = NLaLyr+NEuLyr in '//trim(filmor)
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            elseif (nlalyr >= 0) then
               !
               ! NLaLyr specified and MxNULyr
               !
               neulyr = mxnulyr - nlalyr
               if (neulyr < 0) then
                  errmsg = 'NLaLyr must be less than MxNULyr in '//trim(filmor)
                  call write_error(errmsg, unit=lundia)
               end if
            else
               !
               ! NEuLyr specified and MxNULyr
               !
               nlalyr = mxnulyr - neulyr
               if (nlalyr < 0) then
                  errmsg = 'NEuLyr must be less than MxNULyr in '//trim(filmor)
                  call write_error(errmsg, unit=lundia)
               end if
            end if
         end if
         mxnulyr = nlalyr + neulyr
         txtput1 = 'Number of Lagrangian layers'
         write (lundia, '(2a,i20)') txtput1, ':', nlalyr
         txtput1 = 'Number of Eulerian layers'
         write (lundia, '(2a,i20)') txtput1, ':', neulyr
         !
         if (mxnulyr > 0) then
            thunlyr = rmissval
            call prop_get(mor_ptr, 'Underlayer', 'ThUnLyr', thunlyr)
            theulyr = thunlyr
            thlalyr = thunlyr
            call prop_get(mor_ptr, 'Underlayer', 'ThEuLyr', theulyr)
            call prop_get(mor_ptr, 'Underlayer', 'ThLaLyr', thlalyr)
            !
            if (nlalyr > 0) then
               txtput1 = 'Thickness of Lagrangian underlayers'
               write (lundia, '(2a,e20.4)') txtput1, ':', thlalyr
               if (thlalyr <= 0.0_fp) then
                  errmsg = 'ThLaLyr should be positive in '//trim(filmor)
                  call write_error(errmsg, unit=lundia)
                  error = .true.
                  return
               end if
            end if
            if (neulyr > 0) then
               txtput1 = 'Thickness of Eulerian underlayers'
               write (lundia, '(2a,e20.4)') txtput1, ':', thlalyr
               if (theulyr <= 0.0_fp) then
                  errmsg = 'ThEuLyr should be positive in '//trim(filmor)
                  call write_error(errmsg, unit=lundia)
                  error = .true.
                  return
               end if
            end if
         end if
         !
         call prop_get(mor_ptr, 'Underlayer', 'UpdTopLyr', updtoplyr)
         if (updtoplyr < TOPLYR_POR_RESET .or. updtoplyr > TOPLYR_POR_UPDATE) then
            errmsg = 'UpdTopLyr should be 1-2 in ' // trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         !
         call prop_get(mor_ptr, 'Underlayer', 'UpdBaseLyr', updbaselyr)
         if (updbaselyr < BASELYR_UPDATED .or. updbaselyr > BASELYR_CONST_THK) then
            errmsg = 'UpdBaseLyr should be 1-5 in '//trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         !
         txtput1 = 'Base layer composition'
         select case (updbaselyr)
         case (BASELYR_UPDATED)
            txtput2 = ' computed separately'
         case (BASELYR_CONST_FRC)
            txtput2 = ' constant'
         case (BASELYR_COPY_FRC)
            txtput2 = ' same as layer above'
         case (BASELYR_CONST)
            txtput1 = 'Base layer composition and thickness'
            txtput2 = '            constant'
         case (BASELYR_CONST_THK)
            txtput1 = 'Base layer comp.'
            txtput2 = ' updated, thk fixed'
         case default
            txtput2 = ' <unknown>'
         end select
         write (lundia, '(3a)') txtput1, ':', txtput2
         !
         ! Mixing between layers
         !
         call prop_get(mor_ptr, 'Underlayer', 'IDiffusion', idiffusion)
         txtput1 = 'Mixing between layers'
         if (idiffusion > BDIFF_NONE) then
            txtput2 = '                 YES'
         else
            txtput2 = '                  NO'
         end if
         write (lundia, '(3a)') txtput1, ':', txtput2
         if (idiffusion > BDIFF_NONE) then
            call prop_get(mor_ptr, 'Underlayer', 'NDiff', ndiff)
            txtput1 = '# diffusion coefficients in z-direction'
            write (lundia, '(2a,i20)') txtput1, ':', ndiff
            if (ndiff < 0) then
               errmsg = 'Number of diffusion coefficients should be 0 or more in '//trim(filmor)
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end if
         end if
         !
         ! Diffusion in active-layer model
         !
         call prop_get(mor_ptr, 'Underlayer', 'IALDiff', active_layer_diffusion)
      case default
      end select
      !
      ! Numerical settings
      !
      track_shortage = iunderlyr > BED_MIXED ! default off for standard bed composition
      call prop_get(mor_ptr, 'Numerics', 'TrackMassShortage', track_shortage)
      if (track_shortage) then
         call prop_get(mor_ptr, 'Numerics', 'MinMassShortWarning', minmass)
         call prop_get(mor_ptr, 'Numerics', 'MaxNumShortWarning', maxwarn)
      end if
      !
      if (allocmorlyr(morlyr) /= 0) then
         errmsg = 'RDMORLYR: memory alloc error'
         call write_error(errmsg, unit=lundia)
         error = .true.
         return
      end if
      !
      ! underlayer mechanism parameters
      !
      select case (iunderlyr)
      case (BED_LAYERED)
         if (idiffusion > BDIFF_NONE) then
            !
            ! Diffusion coefficient
            !
            associate (kdiff => morlyr%settings%kdiff)
               call prop_get(mor_ptr, 'Underlayer', 'Diffusion', filmor, is_float, temp, filename)
               if (is_float) then
                  txtput1 = 'Constant diffusion coefficient'
                  temp = 0.0_fp
                  call prop_get(mor_ptr, 'Underlayer', 'Diffusion', temp)
                  kdiff = temp
                  zdiff = 0.0_fp
                  write (lundia, '(2a,e20.4)') txtput1, ':', temp
               else
                  inquire (file=filename, exist=ex)
                  if (ex) then
                     txtput1 = 'Diffusion coefficient from file'
                     write (lundia, '(3a)') txtput1, ':', filename
                     !
                     call rdinidiff(lundia, filename, ndiff, kdiff, &
                                  & zdiff, griddim, error)
                     if (error) return
                  else
                     call write_error('Diffusion file '//filename//' does not exist', unit=lundia)
                     error = .true.
                     return
                  end if
               end if
            end associate !kdiff
         end if
         !
         ! Get the following pointers after allocating the memory for the arrays
         !
         !
         txtput1 = 'Thickness transport layer'
         associate (ttlform => morpar%ttlform)
            call prop_get(mor_ptr, 'Underlayer', 'TTLForm', ttlform)
            select case (ttlform)
            case (ACTIVE_LAYER_DIFFUSION_XY)
               !
               ! Transport layer thickness constant in time:
               ! uniform or spatially varying thickness
               !
               associate (thtrlyr => morlyr%settings%thtrlyr, ttlfil => morpar%ttlfil)
                  call prop_get(mor_ptr, 'Underlayer', 'ThTrLyr', filmor, is_float, thtrlyr(1), filename)
                  if (is_float) then
                     write (lundia, '(2a,e20.4)') txtput1, ':', thtrlyr(1)
                     !
                     if (thtrlyr(1) <= 0.0_fp) then
                        call write_error('ThTrLyr should be positive in '//trim(filmor), unit=lundia)
                        error = .true.
                        return
                     end if
                     do it = nmlb, nmub
                        thtrlyr(it) = thtrlyr(1)
                     end do
                  else
                     inquire (file=filename, exist=ex)
                     if (ex) then
                        write (lundia, '(3a)') txtput1, ':', filename
                        ttlfil = filename
                        !
                        call depfil_stm(lundia, error, filename, fmttmp, &
                                      & thtrlyr, 1, 1, griddim, errmsg)
                        if (error) then
                           call write_error(errmsg, unit=lundia)
                           call write_error('Unable to read transport layer thickness from '//filename, unit=lundia)
                           return
                        end if
                     else
                        call write_error('Transport layer thickness file '//filename//' does not exist', unit=lundia)
                        error = .true.
                        return
                     end if
                  end if
               end associate !thtrlyr, ttlfil
            case (2, 3)
               !
               ! Transport layer thickness proportional to
               ! the water depth (2) or dune height (3)
               !
               associate (ttlalpha => morpar%ttlalpha, ttlmin => morpar%ttlmin)
                  call prop_get(mor_ptr, 'Underlayer', 'TTLAlpha', ttlalpha)
                  call prop_get(mor_ptr, 'Underlayer', 'TTLMin', ttlmin)
                  !
                  txtput2 = ' max(a*H,b)'
                  if (ttlform == 3) then
                     txtput2 = ' max(a*Hdune,b)'
                     if (.not. lfbedfrm) then
                        errmsg = 'TTLForm=3 can only be used when dunes are computed'
                        call write_error(errmsg, unit=lundia)
                        error = .true.
                        return
                     end if
                  end if
                  write (lundia, '(3a)') txtput1, ':', txtput2
                  txtput1 = '  a'
                  write (lundia, '(2a,e20.4)') txtput1, ':', ttlalpha
                  txtput1 = '  b'
                  write (lundia, '(2a,e20.4)') txtput1, ':', ttlmin
               end associate !ttlalpha, ttlmin
            case default
               errmsg = 'Invalid transport layer thickness option specified in '//trim(filmor)
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end select
         end associate !ttlform
         !
         if (exchlyr) then
            associate (thexlyr => morlyr%settings%thexlyr, telfil => morpar%telfil, telform => morpar%telform)
               txtput1 = 'Thickness exchange layer'
               call prop_get(mor_ptr, 'Underlayer', 'TELForm', telform)
               select case (telform)
               case (1)
                  !
                  ! Exchange layer thickness constant in time:
                  ! uniform or spatially varying thickness
                  !
                  call prop_get(mor_ptr, 'Underlayer', 'ThExLyr', filmor, is_float, thexlyr(1), filename)
                  if (is_float) then
                     write (lundia, '(2a,e20.4)') txtput1, ':', thexlyr(1)
                     !
                     if (thexlyr(1) <= 0.0_fp) then
                        errmsg = 'ThExLyr should be positive in '//trim(filmor)
                        call write_error(errmsg, unit=lundia)
                        error = .true.
                        return
                     end if
                     do it = nmlb, nmub
                        thexlyr(it) = thexlyr(1)
                     end do
                  else
                     inquire (file=filename, exist=ex)
                     if (ex) then
                        write (lundia, '(3a)') txtput1, ':', filename
                        telfil = filename
                        !
                        call depfil_stm(lundia, error, filename, fmttmp, &
                                      & thexlyr, 1, 1, griddim, errmsg)
                        if (error) then
                           call write_error(errmsg, unit=lundia)
                           call write_error('Unable to read exchange layer thickness from '//trim(filename), unit=lundia)
                           return
                        end if
                     else
                        call write_error('Exchange layer thickness file '//filename//' does not exist', unit=lundia)
                        error = .true.
                        return
                     end if
                  end if
               case default
                  errmsg = 'Invalid exchange layer thickness option specified in '//trim(filmor)
                  call write_error(errmsg, unit=lundia)
                  error = .true.
                  return
               end select
            end associate !thexlyr, telfil, telform
         end if
         !
         ! HANNEKE
         !
         istat = bedcomp_getpointer_integer(morlyr, 'IHidExpTrCrs', ihidexptrcrs)
         if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'IMobility', imobility)
         if (istat /= 0) then
            errmsg = 'Memory problem in RDMORLYR'
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         !
         if (crslyr .or. active_layer_to_substrate_flux == ACTIVE_LAYER_TO_SUBSTRATE_FLUX_IMMOBILE_FIRST) then
            if (crslyr) then
               call prop_get(mor_ptr, 'Underlayer', 'IHidExpTrCrs', ihidexptrcrs)
               txtput1 = 'Mobility model for vertical sorting'
            else
               txtput1 = 'Mobility model for substrate flux'
            end if
            call prop_get(mor_ptr, 'Underlayer', 'IMobility', imobility)
            !
            select case (imobility)
            case (MOBILITY_OFF)
               txtput3 = ' not used'
            case (MOBILITY_DISCRETE)
               txtput3 = ' Shields curve and discrete mobility'
            case (MOBILITY_SHIELDS)
               txtput3 = ' Shields curve and continuous mobility'
            case (MOBILITY_WILCOCKMCARDELL)
               txtput3 = ' Wilcock and McArdell (1997)'
            case (MOBILITY_SEDTRANS)
               txtput3 = ' Critical 0.047 and discrete mobility'
            case default
               txtput3 = ' not used'
               errmsg = 'Unknown [UnderLayer] IMobility specified in .mor file'
               write (lundia, '(3a)') txtput1, ':', txtput3
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end select
            write (lundia, '(3a)') txtput1, ':', txtput3
            if (active_layer_to_substrate_flux == ACTIVE_LAYER_TO_SUBSTRATE_FLUX_IMMOBILE_FIRST .and. &
                & imobility == MOBILITY_OFF) then
               errmsg = 'ALSflux=2 (Immobile first) requires IMobility different from 0 in '//trim(filmor)
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end if
         end if

         if (crslyr) then
            associate (telfil => morpar%telfil)
               istat = bedcomp_getpointer_realfp(morlyr, 'A_max', a_max)
               if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'SinkFrac_max', sinkfrac_max)
               if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'asfm', asfm)
               if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'bsfm', bsfm)
               if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'sigma_sfm', sigma_sfm)
               if (istat /= 0) then
                  errmsg = 'Memory problem in RDMORLYR'
                  call write_error(errmsg, unit=lundia)
                  error = .true.
                  return
               end if
               call prop_get(mor_ptr, 'Underlayer', 'Amax', a_max)
               call prop_get(mor_ptr, 'Underlayer', 'SinkFracMax', sinkfrac_max)
               !
               call prop_get(mor_ptr, 'Underlayer', 'Asfm', asfm)
               call prop_get(mor_ptr, 'Underlayer', 'Bsfm', bsfm)
               call prop_get(mor_ptr, 'Underlayer', 'Sigsfm', sigma_sfm)
               !
               istat = bedcomp_getpointer_realfp(morlyr, 'ThCLyr', thclyr)
               if (istat /= 0) then
                  errmsg = 'Memory problem in RDMORLYR'
                  call write_error(errmsg, unit=lundia)
                  error = .true.
                  return
               end if
               !
               ! Coarse layer thickness constant in time:
               ! uniform or spatially varying thickness
               !
               txtput1 = 'Thickness coarse layer'
               telfil = ''
               call prop_get(mor_ptr, 'Underlayer', 'ThCLyr', telfil)
               !
               ! Intel 7.0 crashes on an inquire statement when file = ' '
               !
               if (telfil == ' ') telfil = 'dummyname'
               inquire (file=telfil, exist=ex)
               !
               if (ex) then
                  write (lundia, '(3a)') txtput1, ':', telfil
                  !
                  ! read data from file
                  !
                  call depfil(lundia, error, telfil, fmttmp, &
                            & thclyr, 1, 1, griddim)
                  if (error) then
                     errmsg = 'Unable to read transport layer thickness from '//trim(telfil)
                     call write_error(errmsg, unit=lundia)
                     return
                  end if
               else
                  telfil = ' '
                  call prop_get(mor_ptr, 'Underlayer', 'ThCLyr', thclyr(1))
                  if (thclyr(1) <= 0) then
                     errmsg = 'ThCLyr should be positive in '//trim(filmor)
                     call write_error(errmsg, unit=lundia)
                     error = .true.
                     return
                  end if
                  thclyr(:) = thclyr(1)
                  !
                  write (lundia, '(2a,e20.4)') txtput1, ':', thclyr(1)
               end if
            end associate !telfil
         end if
         !
         !
         ! Active-layer diffusion
         !
         associate (aldiff => morlyr%settings%aldiff, aldifffil => morpar%aldifffil)
            select case (active_layer_diffusion)
            case (ACTIVE_LAYER_DIFFUSION_OFF)
               !
               !NO diffusion in active-layer model
               !
               txtput1 = 'Diffusion in active-layer model'
               write (lundia, '(3a)') txtput1, ':', '                  NO'
               morpar%moroutput%aldiff = .false. !if you request the output but there is no diffusion, we do no write it.
            case (ACTIVE_LAYER_DIFFUSION_XY)
               !
               !YES diffusion in active-layer mode
               !
               txtput1 = 'Diffusion in active-layer model'
               write (lundia, '(3a)') txtput1, ':', '                 YES'
               !
               ! constant value or xy-val file (use of flag `ALDiff`)
               !
               aldiff(1) = rmissval
               call prop_get(mor_ptr, 'Underlayer', 'ALDiff', filmor, is_float, aldiff(1), filename)
               if (is_float) then
                  if (comparereal(aldiff(1), rmissval, EPS) == 0) then
                     errmsg = 'File in ALDiff '//filename//' not found in '//trim(filmor)
                     call write_error(errmsg, unit=lundia)
                     error = .true.
                     return
                  elseif (aldiff(1) <= 0.0_fp) then
                     call write_error('ALDiff should be positive in '//trim(filmor), unit=lundia)
                     error = .true.
                     return
                  end if
                  do it = nmlb, nmub
                     aldiff(it) = aldiff(1)
                  end do
                  !
                  txtput1 = 'Constant active-layer diffusion'
                  write (lundia, '(2a,e20.4)') txtput1, ':', aldiff(1)
               else
                  inquire (file=filename, exist=ex)
                  if (ex) then
                     txtput1 = 'Active-layer diffusion from file'
                     write (lundia, '(3a)') txtput1, ':', filename
                     aldifffil = filename
                     !
                     call depfil_stm(lundia, error, filename, fmttmp, &
                                   & ALDiff, 1, 1, griddim, errmsg)
                     if (error) then
                        call write_error(errmsg, unit=lundia)
                        call write_error('Unable to read active-layer diffusion from file '//filename, unit=lundia)
                        return
                     end if
                  else
                     call write_error('Active-layer diffusion file '//filename//' does not exist', unit=lundia)
                     error = .true.
                     return
                  end if
               end if
            case default
               !
               ! CASE NOT DEALT WITH
               !
               errmsg = 'Method for diffusion in active-layer model should be 1 in file'//trim(filmor)
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end select !active_layer_diffusion
         end associate !aldiff
      case default
      end select !iunderlyr
      !
      ! Boundary conditions
      !
      do i = 1, size(mor_ptr%child_nodes)
         !
         ! Does mor_ptr contain a child with name 'Boundary' (converted to lower case)?
         !
         morbound_ptr => mor_ptr%child_nodes(i)%node_ptr
         bndname = tree_get_name(morbound_ptr)
         if (trim(bndname) /= 'boundary') cycle
         bndname = ''
         call prop_get(morbound_ptr, '*', 'Name', bndname)
         found = .false.
         do j = 1, nto
            !
            ! Search known boundaries for match
            !
            if (bndname == nambnd(j)) then
               found = .true.
               exit
            end if
         end do
         if (.not. found) then
            if (parll) then
               errmsg = 'Boundary "'//trim(bndname)//'" in '//trim(filmor)//' not found. As this is a parallel run, it must be in another partition.' !while not an error message, we use this variable because it is allocated to 256
               write (lundia, '(a)') errmsg
               cycle
            else
               errmsg = 'Unknown boundary "'//trim(bndname)//'" in '//trim(filmor)
               call write_error(errmsg, unit=lundia)
               error = .true.
               return
            end if
         end if
         !
         call prop_get(morbound_ptr, '*', 'ICmpCond', cmpbnd(j)%icond)
         if (cmpbnd(j)%icond < 0 .or. cmpbnd(j)%icond > 3) then
            errmsg = 'Invalid composition boundary condition at "'//trim(bndname)//'" in '//trim(filmor)
            call write_error(errmsg, unit=lundia)
            error = .true.
            return
         end if
         !
      end do
      do j = 1, nto
         txtput1 = 'Boundary name'
         write (lundia, '(2a,a20)') txtput1, ':', trim(nambnd(j))
         !
         txtput1 = '  Composition condition prescribed'
         select case (cmpbnd(j)%icond)
         case (0)
            txtput2 = '                free'
            parname = ' '
         case (1)
            txtput2 = '               fixed'
            parname = ' '
         case (2)
            txtput1 = '  Mass fraction condition prescribed'
            txtput2 = '         time series'
            parname = 'mass fraction'
            nval = lsedtot
         case (3)
            txtput1 = '  Volume fraction condition prescribed'
            txtput2 = '         time series'
            parname = 'volume fraction'
            nval = lsedtot
         end select
         write (lundia, '(3a)') txtput1, ':', txtput2
         !
         ! Check boundary conditions
         !
         if (parname /= ' ') then
            associate (bcmfile => morpar%bcmfile, bcmfilnam => morpar%bcmfilnam)
               if (bcmfilnam /= ' ') then
                  !
                  ! Find entries in table
                  !
                  call gettable(bcmfile, nambnd(j), trim(parname), &
                                  & cmpbnd(j)%ibcmt(1), cmpbnd(j)%ibcmt(2), &
                              & cmpbnd(j)%ibcmt(3), 1, errmsg)
                  if (errmsg /= ' ') then
                     call write_error(errmsg, unit=lundia)
                     error = .true.
                     return
                  end if
                  cmpbnd(j)%ibcmt(4) = 1
                  txtput1 = '  Variation along boundary'
                  !
                  ! Check entries in table
                  !
                  if (cmpbnd(j)%ibcmt(3) == nval) then
                     !
                     ! Uniform values
                     !
                     txtput2 = '             uniform'
                     write (lundia, '(3a)') txtput1, ':', txtput2
                     i = 0
                     do l = 1, lsedtot
                        i = i + 1
                        parnames(i) = trim(parname)//' '//trim(namsed(l))
                     end do
                     !
                     call checktableparnames(bcmfile, parnames, &
                                               & cmpbnd(j)%ibcmt(1), cmpbnd(j)%ibcmt(2), &
                                           & cmpbnd(j)%ibcmt(3), errmsg)
                     if (errmsg /= ' ') then
                        call write_error(errmsg, unit=lundia)
                        error = .true.
                        return
                     end if
                     call checktable(bcmfile, &
                                       & cmpbnd(j)%ibcmt(1), cmpbnd(j)%ibcmt(2), &
                                   & cmpbnd(j)%ibcmt(3), CHKTAB_POSITIVE, errmsg)
                     if (errmsg /= ' ') then
                        call write_error(errmsg, unit=lundia)
                        error = .true.
                        return
                     end if
                  elseif (cmpbnd(j)%ibcmt(3) == nval * 2) then
                     !
                     ! Values at "end A" and "end B"
                     !
                     txtput2 = '              linear'
                     write (lundia, '(3a)') txtput1, ':', txtput2
                     i = 0
                     do l = 1, lsedtot
                        i = i + 1
                        parnames(i) = trim(parname)//' '//trim(namsed(l))//' end A'
                        parnames(nval + i) = trim(parname)//' '//trim(namsed(l))//' end B'
                     end do
                     !
                     call checktableparnames(bcmfile, parnames, &
                                               & cmpbnd(j)%ibcmt(1), cmpbnd(j)%ibcmt(2), &
                                           & cmpbnd(j)%ibcmt(3), errmsg)
                     if (errmsg /= ' ') then
                        call write_error(errmsg, unit=lundia)
                        error = .true.
                        return
                     end if
                     call checktable(bcmfile, &
                                       & cmpbnd(j)%ibcmt(1), cmpbnd(j)%ibcmt(2), &
                                   & cmpbnd(j)%ibcmt(3), CHKTAB_POSITIVE, errmsg)
                     if (errmsg /= ' ') then
                        call write_error(errmsg, unit=lundia)
                        error = .true.
                        return
                     end if
                  else
                     !
                     ! Invalid number of values specified
                     !
                     errmsg = 'Invalid number of parameters specified for '''// &
                            & trim(parname)//''' at '''//nambnd(j)//''' in '// &
                            & trim(bcmfilnam)
                     call write_error(errmsg, unit=lundia)
                     error = .true.
                     return
                  end if
               else
                  errmsg = 'Missing input file for morphological boundary conditions'
                  call write_error(errmsg, unit=lundia)
                  error = .true.
                  return
               end if
            end associate !bcmfile
         end if
      end do
      !
      ! Initial Bed Composition (Overrules)
      !
      associate (flcomp => morpar%flcomp)
         flcomp = ''
         call prop_get(mor_ptr, 'Underlayer', 'IniComp', flcomp)
         !
         if (iunderlyr /= BED_LAYERED .and. flcomp /= ' ') then
            write (lundia, '(a)') 'WARNING: IniComp keyword only supported for IUnderLyr=2'
            flcomp = ' '
         end if
         txtput1 = 'Initial bed composition'
         if (flcomp == ' ') then
            txtput2 = 'from sediment file'
            write (lundia, '(2a,a20)') txtput1, ':', trim(txtput2)
         else
            txtput2 = 'from IniComp file -'
            write (lundia, '(3a)') txtput1, ':', trim(flcomp)
         end if
      end associate !flcomp
      !
      write (lundia, '(a)') '*** End    of underlayer input'
      write (lundia, *)
      !
      ! consolidation parameters
      !
      if (iconsolidate /= CONSOL_NONE) then
          write (lundia, '(a)') '*** Start of consolidation input'

          if (iporosity == POROS_SVFRAC0 .or. morlyr%settings%ierosion == EROS_LE_HIR) then
             call prop_get(mor_ptr, 'Consolidate', 'svfrac0', morlyr%settings%svfrac0)
             txtput1 = 'Solid volume fraction for new deposits'
             write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%svfrac0
          endif

          if (iporosity == POROS_SVFRAC0SM) then
             call prop_get(mor_ptr, 'Consolidate', 'svfrac0m', morlyr%settings%svfrac0m)
             txtput1 = 'Solid volume fraction for new mud deposits'
             write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%svfrac0m

             call prop_get(mor_ptr, 'Consolidate', 'svfrac0s', morlyr%settings%svfrac0s)
             txtput1 = 'Solid volume fraction for new sand deposits'
             write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%svfrac0s
          endif

          call prop_get(mor_ptr, 'Consolidate', 'ky', morlyr%settings%ky)
          txtput1 = 'Strength coefficient'
          write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%ky

          call prop_get(mor_ptr, 'Consolidate', 'nf', morlyr%settings%nf)
          txtput1 = 'Fractal dimension, nf'
          write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%nf

          call prop_get(mor_ptr, 'Consolidate', 'ksigma', morlyr%settings%ksigma)
          txtput1 = 'Effective stress coefficient, ksigma'
          write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%ksigma

          call prop_get(mor_ptr, 'Consolidate', 'kk', morlyr%settings%kk)
          txtput1 = 'Permeability coefficient, kk'
          write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%kk

          select case (iconsolidate)
          case (CONSOL_GIBSON) ! Gibson model parameters

              call prop_get(mor_ptr, 'Consolidate', 'ksigma0', morlyr%settings%ksigma0)
              txtput1 = 'Effective stress coefficient, ksigma0'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%ksigma0

              call prop_get(mor_ptr, 'Consolidate', 'kbioturb', morlyr%settings%kbioturb)
              txtput1 = 'Bioturbation coefficient, kb'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%kbioturb

              call prop_get(mor_ptr, 'Consolidate', 'rtcontmor', morlyr%settings%confac)
              call prop_get(mor_ptr, 'Consolidate', 'confac', morlyr%settings%confac)
              txtput1 = 'Ratio con/mor time scales, confac'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%confac

              call prop_get(mor_ptr, 'Consolidate', 'thtrconcr', morlyr%settings%thtrconcr)
              txtput1 = 'Minimum thickness active layer for consolidation'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%thtrconcr

              call prop_get(mor_ptr, 'Consolidate', 'imixtr', morlyr%settings%imixtr)
              txtput1 = 'Flag for replenish active layer, imixtr'
              write (lundia, '(2a,i2)') txtput1, ':', morlyr%settings%imixtr

              call prop_get(mor_ptr, 'Consolidate', 'svgel', morlyr%settings%svgel)
              txtput1 = 'Gelling volume fraction, svgel'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%svgel

              call prop_get(mor_ptr, 'Consolidate', 'svmax', morlyr%settings%svmax)
              txtput1 = 'Maximum volume fraction, svmax'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%svmax

          case (CONSOL_DECON) ! Dynamic Equilibrium CONsolidation (DECON) parameters
              call prop_get(mor_ptr, 'Consolidate', 'dtcon', morlyr%settings%dtdecon)
              call prop_get(mor_ptr, 'Consolidate', 'dtdecon', morlyr%settings%dtdecon)
              txtput1 = 'DECON consolidation update time step (s)'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%dtdecon

              call prop_get(mor_ptr, 'Consolidate', 'NConLyr', morlyr%settings%nconlyr)
              txtput1 = 'Number of consolidating layers'
              write (lundia, '(2a,i3)') txtput1, ':', nconlyr
              if (nconlyr<1 .or. nconlyr>mxnulyr) then
                 write(errmsg,'(a,i0,2a)') 'Number of consolidating under layers should be in range 1 to ',mxnulyr,' in ',trim(filmor)
                 call write_error(errmsg, unit=lundia)
                 error = .true.
                 return
              endif

              call prop_get(mor_ptr, 'Consolidate', 'maxTotalThickDeconLyrs', morlyr%settings%max_total_thick_decon_lyrs)
              txtput1 = 'Maximum total thickness consolidating layers'
              if (morlyr%settings%max_total_thick_decon_lyrs <= 0.0_fp) then
                 write(errmsg,'(2a)') 'Maximum total thickness consolidating layers should be positive in ',trim(filmor)
                 call write_error(errmsg, unit=lundia)
                 error = .true.
                 return
              endif
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%max_total_thick_decon_lyrs

              call prop_get(mor_ptr, 'Consolidate', 'plyrstr', morlyr%settings%plyrstr)
              txtput1 = 'Percentage of each layer'
              plyrstr = morlyr%settings%plyrstr
              write (lundia, '(3a)') txtput1, ':', trim(plyrstr)

              !! read in plyrthk from string 'plyrstr' in *.mor file
              lenc = 999
              call str_lower(plyrstr, lenc)
              call remove_leading_spaces(plyrstr, lenc)
              !
              ! Process string
              !
              call scannr( plyrstr,       1,      len(plyrstr), nxxuser,   itype, &
                        &  ifield,  rfield,  cfield,  lenchr,  maxfld,  .true., &
                        & .false., .false.)

              if (nxxuser < 0) then
                 errmsg = 'Cannot interpret Plyrstr string in '//trim(filmor)
                 call write_error(errmsg, unit=lundia)
                 error = .true.
                 return
              endif
              do i = 1, nxxuser
                 if (itype(i) == 1) then
                    rfield(i) = ifield(i)
                 elseif (itype(i) == 3) then
                    errmsg = 'Cannot interpret Plyrstr string in '//trim(filmor)
                    call write_error(errmsg, unit=lundia)
                    error = .true.
                    return
                 endif
              enddo
              !
              ! allocate memory for percentages of layer thickness
              !
              allocate (morlyr%settings%plyrthk(morlyr%settings%nconlyr), stat = istat)
              !
              ! Update local pointer
              !
              if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'PLyrThk'             , plyrthk)
              plyrthksum = 0.0_fp
              !
              ! Copy percentages
              !
              do i = 1, morlyr%settings%nconlyr
                 !
                 plyrthk(i) = rfield(i)/100.0_fp
                 if (plyrthk(i) <= 0.0_fp .or. plyrthk(i) >= 1.0_fp) then
                    errmsg = 'Percentage of lyr should lie between 0 and 100'
                    call write_error(errmsg, unit=lundia)
                    error = .true.
                    return
                 endif
                 plyrthksum = plyrthksum + plyrthk(i)
              enddo
              ! check if plyrthksum == 1.0
              if (comparereal(plyrthksum,1.0_fp) /= 0) then
                  errmsg = 'Sum values in keyword plyrstr in *.mor file and should equal 1.0'
                  call write_error(errmsg, unit=lundia)
                  error = .true.
                  return
              endif
              !
              deallocate(itype)
              deallocate(ifield)
              deallocate(lenchr)
              deallocate(rfield)
              deallocate(cfield)
          end select

          if (iconsolidate == CONSOL_TERZAGHI) then
              if (morlyr%settings%include_peat) then
                 call prop_get(mor_ptr, 'peat', 'peatfrac', morlyr%settings%peatfrac)
                 txtput1 = 'peatfrac'
                 write (lundia, '(2a,i2)') txtput1, ':', morlyr%settings%peatfrac
                 if (morlyr%settings%peatfrac <= PEATFRAC_DISABLED .or. &
                     morlyr%settings%peatfrac > morlyr%settings%nfrac) then
                    write(errmsg,'(a,i0,2a)') 'Peat fraction should be in range 1 to ',morlyr%settings%nfrac,' in ',trim(filmor)
                    call write_error(errmsg, unit=lundia)
                    error = .true.
                    return
                 endif

                 call prop_get(mor_ptr, 'peat', 'LOI', morlyr%settings%peatloi)
                 txtput1 = 'LOI'
                 write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%peatloi

                 call prop_get(mor_ptr, 'peat', 'Peatthick', morlyr%settings%peatthick)
                 txtput1 = 'Peatthick'
                 write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%peatthick
              endif

              call prop_get(mor_ptr, 'Consolidate', 'minporm', morlyr%settings%minporm)
              txtput1 = 'critical porosity for mud, minporm'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%minporm

              call prop_get(mor_ptr, 'Consolidate', 'minpors', morlyr%settings%minpors)
              txtput1 = 'critical porosity for sand, minpors'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%minpors

              call prop_get(mor_ptr, 'Consolidate', 'porini', morlyr%settings%porini)
              txtput1 = 'porosity threshold before consolidation starts'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%porini

              call prop_get(mor_ptr, 'Consolidate', 'crmsec', morlyr%settings%crmsec)
              txtput1 = 'secondary consolidation rate of mud fraction'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%crmsec

              call prop_get(mor_ptr, 'Consolidate', 'crmud', morlyr%settings%crmud)
              txtput1 = 'consolidation rate of mud fraction'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%crmud

              call prop_get(mor_ptr, 'Consolidate', 'crsand', morlyr%settings%crsand)
              txtput1 = 'consolidation rate of sand fraction'
              write (lundia, '(2a,ES20.4)') txtput1, ':', morlyr%settings%crsand

          endif

          write (lundia, '(a)') '*** End   of consolidation input'
          write (lundia, '(a)') ' '
      endif
      !
      call set_sediment_properties_for_the_morphological_layers(iporosity, morlyr, sedpar)
      !
      deallocate (parnames, stat=istat)
      !
   end subroutine rdmorlyr

subroutine rderosion(lundia, mor_ptr, ierosion, erosion_config)
    use properties
    use bedcomposition_module
    !
    implicit none
!
! Arguments
!
    integer                                                       :: lundia         !< unit number of diagnostic file
    integer                                         , intent(in)  :: ierosion       !< bed erodibility setting
    type(tree_data)                                 , pointer     :: mor_ptr        !< pointer to configuration file in memory
    type(erosion_settings)                          , pointer     :: erosion_config !< bed erodibility parameters

    character(40)            :: txtput1

    select case(ierosion)
    case (EROS_WHITEHOUSE)
        ! no parameters

    case (EROS_LE_HIR)
        call prop_get(mor_ptr, 'Erosion', 'C0', erosion_config%C0)
        txtput1 = 'C0 used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%C0

        call prop_get(mor_ptr, 'Erosion', 'alpha_lehir', erosion_config%alpha_lehir)
        txtput1 = 'alpha_lehir used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha_lehir

        call prop_get(mor_ptr, 'Erosion', 'alpha_me', erosion_config%alpha_me)
        txtput1 = 'alpha_me used in Me calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha_me

    case (EROS_ALONSO)
        call prop_get(mor_ptr, 'Erosion', 'C0', erosion_config%C0)
        txtput1 = 'C0 used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%C0

        call prop_get(mor_ptr, 'Erosion', 'alpha_lehir', erosion_config%alpha_lehir)
        txtput1 = 'alpha_lehir used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha_lehir

        call prop_get(mor_ptr, 'Erosion', 'alpha_me', erosion_config%alpha_me)
        txtput1 = 'alpha_me used in Me calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha_me

    case (EROS_WINTERWERP)
        call prop_get(mor_ptr, 'Erosion', 'A', erosion_config%A)
        txtput1 = 'A used in PI index calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%A

        call prop_get(mor_ptr, 'Erosion', 'C0', erosion_config%C0)
        txtput1 = 'C0 used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%C0

        call prop_get(mor_ptr, 'Erosion', 'd50sed', erosion_config%d50sed)
        txtput1 = 'grain-size of sediment supply'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%d50sed

        call prop_get(mor_ptr, 'Erosion', 'alpha_mix', erosion_config%alpha_mix)
        txtput1 = 'alpha_mix used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha_mix

        call prop_get(mor_ptr, 'Erosion', 'beta_mix', erosion_config%beta_mix)
        txtput1 = 'beta_mix used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%beta_mix

        call prop_get(mor_ptr, 'Erosion', 'alpha', erosion_config%alpha)
        txtput1 = 'alpha used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha

        call prop_get(mor_ptr, 'Erosion', 'beta', erosion_config%beta)
        txtput1 = 'beta used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%beta

        call prop_get(mor_ptr, 'Erosion', 'alpha_winterwerp', erosion_config%alpha_winterwerp)
        txtput1 = 'alpha_winterwerp used in Me calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha_winterwerp

    case (EROS_MUSA)
        call prop_get(mor_ptr, 'Erosion', 'rho_min', erosion_config%rho_min)
        txtput1 = 'rho_min used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%rho_min

        call prop_get(mor_ptr, 'Erosion', 'taucr_min1', erosion_config%taucr_min1)
        txtput1 = 'taucr_min1 used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%taucr_min1

        call prop_get(mor_ptr, 'Erosion', 'alpha1', erosion_config%alpha1)
        txtput1 = 'alpha1 used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha1

        call prop_get(mor_ptr, 'Erosion', 'rho_star', erosion_config%rho_star)
        txtput1 = 'rho_star used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%rho_star

        call prop_get(mor_ptr, 'Erosion', 'taucr_max', erosion_config%taucr_max)
        txtput1 = 'taucr_max used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%taucr_max

        call prop_get(mor_ptr, 'Erosion', 'alpha2', erosion_config%alpha2)
        txtput1 = 'alpha2 used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%alpha2

        call prop_get(mor_ptr, 'Erosion', 'rho_max', erosion_config%rho_max)
        txtput1 = 'rho_max used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%rho_max

        call prop_get(mor_ptr, 'Erosion', 'taucr_min2', erosion_config%taucr_min2)
        txtput1 = 'taucr_min2 used in tera calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%taucr_min2

    case (EROS_VAN_MAREN)
        call prop_get(mor_ptr, 'Erosion', 'a_vanmaren', erosion_config%a_vanmaren)
        txtput1 = 'a_vanmaren coef. used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%a_vanmaren

        call prop_get(mor_ptr, 'Erosion', 'b_vanmaren', erosion_config%b_vanmaren)
        txtput1 = 'b_vanmaren coef. used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%b_vanmaren

        call prop_get(mor_ptr, 'Erosion', 'c_vanmaren', erosion_config%c_vanmaren)
        txtput1 = 'c_vanmaren coef. used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%c_vanmaren

        call prop_get(mor_ptr, 'Erosion', 'd_vanmaren', erosion_config%d_vanmaren)
        txtput1 = 'd_vanmaren coef. used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%d_vanmaren

        call prop_get(mor_ptr, 'Erosion', 'taucr0_mud', erosion_config%taucr0_mud)
        txtput1 = 'taucr0_mud used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%taucr0_mud

        call prop_get(mor_ptr, 'Erosion', 'taucr0_sand', erosion_config%taucr0_sand)
        txtput1 = 'taucr0_sand used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%taucr0_sand

        call prop_get(mor_ptr, 'Erosion', 'rho_min', erosion_config%rho_min)
        txtput1 = 'rho_min used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%rho_min

        call prop_get(mor_ptr, 'Erosion', 'rho_max', erosion_config%rho_max)
        txtput1 = 'rho_max used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%rho_max

        call prop_get(mor_ptr, 'Erosion', 'psand_crit', erosion_config%psand_crit)
        txtput1 = 'psand_crit used in tau_crit_ero calculation'
        write (lundia, '(2a,ES20.4)') txtput1, ':', erosion_config%psand_crit

    end select

end subroutine rderosion

   subroutine set_sediment_properties_for_the_morphological_layers(iporosity, morlyr, sedpar)
      use bedcomposition_module, only: bedcomp_data, setbedfracprop, POROS_IN_DENSITY
      use morphology_data_module, only: sedpar_type
      implicit none

      integer, pointer, intent(in) :: iporosity
      type(bedcomp_data), pointer, intent(inout) :: morlyr
      type(sedpar_type), pointer, intent(inout) :: sedpar

      if (iporosity == POROS_IN_DENSITY) then
         !
         ! porosity is fraction dependent and included in cdryb densities
         !
         call setbedfracprop(morlyr, sedpar%sedtyp, sedpar%sedd50, &
               & sedpar%logsedsig, sedpar%cdryb)
      else
         !
         ! porosity is simulated, the cdryb values are ignored
         !
         call setbedfracprop(morlyr, sedpar%sedtyp, sedpar%sedd50, &
               & sedpar%logsedsig, sedpar%rhosol)
         ! sedpar%cdryb = sedpar%rhosol
      end if

   end subroutine set_sediment_properties_for_the_morphological_layers

   subroutine rdinidiff(lundia, fildiff, ndiff, kdiff, &
                      & zdiff, griddim, error)
!!--description-----------------------------------------------------------------
!
! Reads attribute file for diffusion coefficient in bed
!
!!--declarations----------------------------------------------------------------
      use precision
      use properties
      use grid_dimens_module, only: griddimtype
      !
      implicit none
!
! Global variables
!
      type(griddimtype), target, intent(in) :: griddim !< grid dimensions structure
      integer, intent(in) :: lundia !< unit number for diagnostic file
      character(*), intent(in) :: fildiff !< name of diffusion file
      integer, intent(in) :: ndiff !< number of diffusion coefficients in vertical direction
      real(fp), dimension(ndiff, griddim%nmlb:griddim%nmub), intent(out) :: kdiff !< diffusion coefficients for mixing between layers, units : m2/s
      real(fp), dimension(ndiff), intent(out) :: zdiff !< depth below bed level for which diffusion coefficients are defined, units : m
      logical, intent(out) :: error !< error flag
!
! Local variables
!
      integer :: i
      integer :: ilyr
      integer :: istat
      logical :: ex
      logical :: is_float
      real(fp) :: rmissval
      real(fp) :: temp
      character(10) :: versionstring
      character(80) :: parname
      character(11) :: fmttmp ! Format file ('formatted  ')
      character(:), allocatable :: filename
      character(300) :: message
      type(tree_data), pointer :: mor_ptr
      type(tree_data), pointer :: layer_ptr
!
!! executable statements -------------------------------------------------------
!
      !
      rmissval = -999.0_fp
      versionstring = 'n.a.'
      fmttmp = 'formatted'
      error = .false.
      !
      ! Create Initial Morphology branch in input tree
      !
      call tree_create("Diffusion input", mor_ptr)
      !
      ! Read diffusion-file into tree data structure
      !
      call prop_file('ini', trim(fildiff), mor_ptr, istat)
      if (istat /= 0) then
         select case (istat)
         case (1)
            call write_error(FILE_NOT_FOUND//trim(fildiff), unit=lundia)
         case (3)
            call write_error(PREMATURE_EOF//trim(fildiff), unit=lundia)
         case default
            call write_error(FILE_READ_ERROR//trim(fildiff), unit=lundia)
         end select
         error = .true.
         return
      end if
      !
      ! Check version number of mor input file
      !
      call prop_get(mor_ptr, 'DiffusionFileInformation', 'FileVersion', versionstring)
      if (trim(versionstring) == '01.00') then
         !
         ilyr = 0
         !
         do i = 1, size(mor_ptr%child_nodes) ! loop over child_nodes
            !
            ! Does sed_ptr contain a child with name 'Level' (converted to lower case)?
            !
            layer_ptr => mor_ptr%child_nodes(i)%node_ptr
            parname = tree_get_name(layer_ptr)
            call small(parname, len(parname))
            if (trim(parname) /= 'level') cycle
            !
            ! Increment ilyr, but do not exceed ndiff
            !
            ilyr = ilyr + 1
            if (ilyr > ndiff) then
               call write_error('Diffusion file contains more levels than specified by NDIFF parameter.', unit=lundia)
               error = .true.
               return
            end if
            filename = ' '
            temp = rmissval
            call prop_get(layer_ptr, '*', 'Kdiff', fildiff, is_float, temp, filename)
            if (is_float) then
               if (comparereal(temp, rmissval) == 0) then
                  write (message, '(a,i2,a,a)')  &
                      & 'Missing KDIFF keyword for level ', ilyr, ' in file ', trim(fildiff)
                  call write_error(message, unit=lundia)
                  error = .true.
                  return
               end if
               kdiff(ilyr, :) = temp
            else
               inquire (file=filename, exist=ex)
               if (ex) then
                  call depfil_stm(lundia, error, filename, fmttmp, &
                                & kdiff(ilyr, griddim%nmlb), 1, 1, griddim, message)
                  if (error) then
                     call write_error(message, unit=lundia)
                     call write_error('Unable to read diffusion coefficients from '//filename, unit=lundia)
                     return
                  end if
               else
                  call write_error('Diffusion coefficients file '//filename//' does not exist', unit=lundia)
                  error = .true.
                  return
               end if
            end if
            !
            temp = rmissval
            call prop_get(layer_ptr, '*', 'Zdiff', temp)
            if (comparereal(temp, rmissval) == 0) then
               write (message, '(a,i2,a,a)')  &
                   & 'Missing ZDIFF keyword for level ', ilyr, ' in file ', trim(fildiff)
               call write_error(message, unit=lundia)
               error = .true.
               return
            end if
            zdiff(ilyr) = temp
            if (ilyr > 1 .and. zdiff(ilyr) <= zdiff(ilyr - 1)) then
               write (message, '(a,i2,a,i2,a,a)')  &
                   & '*** ERROR Depth of level ', i, &
                   & ' is smaller than that of level ', i - 1, ' in file ', trim(fildiff)
               call write_error(message, unit=lundia)
               error = .true.
               return
            end if
         end do ! child nodes
         !
         ! Setting values for remaining levels equal to that of level ilyr
         !
         if (ilyr < ndiff) then
            write (message, '(a,i2,a,i2,a, a)')  &
                & 'Number of levels [', ilyr, '] smaller than NDIFF [', ndiff, '] in file ', trim(fildiff)
            call write_warning(message, unit=lundia)
            write (message, '(a,i2)') &
                & 'Setting values for remaining levels equal to that of level ', ilyr
            call write_warning(message, unit=lundia)
            do i = ilyr + 1, ndiff
               kdiff(i, :) = kdiff(ilyr, :)
               zdiff(i) = zdiff(ilyr)
            end do
         end if
      else
         call write_error('Invalid file version of '//trim(fildiff), unit=lundia)
         error = .true.
      end if
      !
   end subroutine rdinidiff

   subroutine rdinimorlyr(lsedtot, lsed, lundia, error, &
                        & dims, morlyr, morpar, sedpar, &
                        & rst_fluff, rst_bedcmp)
!!--description-----------------------------------------------------------------
!
! Reads attribute file for 3D morphology computation
!
!!--declarations----------------------------------------------------------------
      use precision
      use bedcomposition_module
      use properties
      use string_module, only: remove_leading_spaces
      use grid_dimens_module, only: griddimtype
      use morphology_data_module, only: sedpar_type, morpar_type
      use m_depfil_stm
      !
      implicit none
!
! Global variables
!
      type(griddimtype), target, intent(in) :: dims !  grid dimensions
      integer, intent(in) :: lsedtot
      integer, intent(in) :: lsed
      integer :: lundia
      logical, intent(out) :: error
      type(morpar_type), target, intent(in) :: morpar
      type(sedpar_type), target, intent(in) :: sedpar
      type(bedcomp_data) :: morlyr
      logical, intent(in) :: rst_fluff
      logical, intent(in) :: rst_bedcmp
!
! Local variables
!
      integer :: i
      integer :: ibnd
      integer :: ilyr
      integer :: ised
      integer :: istat
      integer :: length
      integer :: nm
      integer :: nm2
      integer :: nmlb
      integer :: nmmax
      integer :: nmub
      real(fp) :: cdrybavg
      real(fp) :: fraction
      real(fp), dimension(lsedtot) :: mfrac
      real(fp) :: mfracsum
      real(fp) :: poros
      real(fp) :: rmissval
      real(fp) :: sedbed
      real(fp) :: svf
      real(fp) :: thick
      real(fp) :: totfrac
      real(fp), dimension(:, :), allocatable :: rtemp
      real(fp), dimension(:), allocatable :: thtemp
      real(fp) :: vfracsum
      logical :: anyfrac
      logical :: anysedbed
      logical :: err2
      logical :: ex
      logical :: is_float
      logical :: success
      character(10) :: lstr
      character(10) :: versionstring
      character(11) :: fmttmp ! Format file ('formatted  ')
      character(80) :: parname
      character(80) :: layertype
      character(:), allocatable :: filename
      character(300) :: message
      type(tree_data), pointer :: mor_ptr
      type(tree_data), pointer :: layer_ptr
      !
      integer, pointer :: iporosity
      integer, pointer :: iunderlyr
      integer, pointer :: nlyr
      real(fp), dimension(:), pointer :: cdryb
      real(fp), dimension(:), pointer :: rhosol
      real(fp), dimension(:), pointer :: sdbuni
      character(10), dimension(:), pointer :: inisedunit
      character(256), dimension(:), pointer :: flsdbd
      character(256), pointer :: flcomp
      real(prec), dimension(:, :), pointer :: bodsed
      real(fp), dimension(:, :), pointer :: mfluff
      real(fp), dimension(:, :, :), pointer :: msed
      real(fp), dimension(:, :), pointer :: thlyr
      real(fp), dimension(:, :), pointer :: svfrac
      real(fp), dimension(:), pointer :: mfluni
      character(20), dimension(:), pointer :: namsed
      character(256), dimension(:), pointer :: mflfil
      character(45) :: txtput1
      character(100) :: txtput3
!
!! executable statements -------------------------------------------------------
!
      cdryb => sedpar%cdryb
      rhosol => sedpar%rhosol
      sdbuni => sedpar%sdbuni
      inisedunit => sedpar%inisedunit
      flsdbd => sedpar%flsdbd
      flcomp => morpar%flcomp
      namsed => sedpar%namsed
      !
      rmissval = -999.0_fp
      fmttmp = 'formatted'
      nmmax = dims%nmmax
      nmlb = dims%nmlb
      nmub = dims%nmub
      error = .false.
      !
      ! Fluff layer
      !
      if (morpar%flufflyr%iflufflyr > 0 .and. .not. rst_fluff) then
         write (lundia, '(a)') '*** Reading fluff layer input'
         !
         ! If not restart then initialize using values specified in input file
         !
         mfluff => morpar%flufflyr%mfluff
         mfluni => morpar%flufflyr%mfluni
         mflfil => morpar%flufflyr%mflfil
         !
         mfluff = 0.0_fp
         !
         do ised = 1, lsed
            if (sedpar%sedtyp(ised) > sedpar%max_mud_sedtyp) cycle ! check for IFORM == -3 instead?
            ! combinepaths already called in rdmor
            if (mfluni(ised) < 0.0_fp) then ! -999 flags filename specified
               inquire (file=mflfil(ised), exist=ex)
               if (ex) then
                  write (lundia, '(a,i0,a)') '   Fraction: ', ised, ' File: '//trim(mflfil(ised))
                  call depfil_stm(lundia, error, mflfil(ised), &
                                & fmttmp, mfluff, lsed, ised, &
                                & dims, message)
                  if (error) then
                     call mess(LEVEL_ERROR, message)
                     return
                  end if
               else
                  call write_error('Fluff mass file '//trim(mflfil(ised))//' does not exist', unit=lundia)
               end if
            else
               write (lundia, '(a,i0,a,f0.3,a)') '   Fraction: ', ised, ' : ', mfluni(ised), trim(inisedunit(ised))
               mfluff(ised, :) = mfluni(ised)
            end if
         end do
         write (lundia, '(a)') '*** End of fluff layer input'
         write (lundia, *)
      end if
      !
      ! Bed layers
      !
      if (.not. rst_bedcmp) then
         write (lundia, '(a,a)') '*** Reading bed layer input from ', trim(flcomp)
         istat = bedcomp_getpointer_integer(morlyr, 'iunderlyr', iunderlyr)
         if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'nlyr', nlyr)
         if (istat == 0) istat = bedcomp_getpointer_realprec(morlyr, 'bodsed', bodsed)
         if (istat == 0) istat = bedcomp_getpointer_integer(morlyr, 'iporosity', iporosity)
         if (iunderlyr == BED_LAYERED) then
            if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'msed', msed)
            if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'thlyr', thlyr)
            if (istat == 0) istat = bedcomp_getpointer_realfp(morlyr, 'svfrac', svfrac)
         end if
         if (istat /= 0) then
            call mess(LEVEL_ERROR, 'Memory problem in RDINIMORLYR')
            error = .true.
            return
         end if
         !
         if (iunderlyr == BED_MIXED .or. flcomp == ' ') then
            !
            ! If not restart and no layer administration, then use the bed composition specified in the sed file.
            !
            write (lundia, '(a)') 'Source: .sed file'
            error = .false.
            do ised = 1, lsedtot
               if (flsdbd(ised) == ' ') then
                  !
                  ! Uniform data has been specified
                  !
                  write (lundia, '(a,i0,a,f0.3,a)') '   Fraction ', ised, ' : ', real(sdbuni(ised), prec), trim(inisedunit(ised))
                  do nm = 1, nmmax
                     bodsed(ised, nm) = real(sdbuni(ised), prec)
                  end do
               else
                  !
                  ! Space varying data has been specified
                  ! Use routine that also read the depth file to read the data
                  !
                  write (lundia, '(a,i0,a,a,a)') '   Fraction ', ised, ' : ', trim(flsdbd(ised)), ' in '//trim(inisedunit(ised))
                  call depfil_stm_double(lundia, error, flsdbd(ised), &
                                       & fmttmp, bodsed, lsedtot, &
                                       & ised, dims, message)
                  if (error) then
                     message = 'RDMORLYR '//message
                     call mess(LEVEL_ERROR, message)
                     return
                  end if
               end if
            end do
            if (iporosity == POROS_IN_DENSITY) then
               do ised = 1, lsedtot
                  if (inisedunit(ised) == 'm') then
                     do nm = 1, nmmax
                        bodsed(ised, nm) = bodsed(ised, nm) * cdryb(ised)
                     end do
                  else
                     !
                     ! inisedunit(ised) = kg/m2
                     ! no conversion needed
                     !
                  end if
               end do
            else
               do ised = 2, lsedtot
                  if (inisedunit(ised) /= inisedunit(1)) then
                     call mess(LEVEL_ERROR, 'All sediment fields in the same layer should have unit.')
                     error = .true.
                     return
                  end if
               end do
               if (inisedunit(1) == 'm') then
                  !
                  ! all input specified as thickness ... we assume that porosity for all fractions is equal ... this is fundamentally different than using cdryb(mud) << cdryb(sand)
                  !
                  do nm = 1, nmmax
                     mfracsum = 0.0_fp
                     do ised = 1, lsedtot
                        mfrac(ised) = bodsed(ised, nm) * rhosol(ised)
                        mfracsum = mfracsum + mfrac(ised)
                     end do
                     if (mfracsum > 0.0_fp) then
                        do ised = 1, lsedtot
                           mfrac(ised) = mfrac(ised) / mfracsum
                        end do
                        !
                        call getporosity(morlyr, mfrac, poros)
                        svf = 1.0_fp - poros
                     else
                        svf = 1.0_fp
                     end if
                     !
                     do ised = 1, lsedtot
                        bodsed(ised, nm) = bodsed(ised, nm) * svf * rhosol(ised)
                     end do
                  end do
               else
                  !
                  ! inisedunit(1) = kg/m2
                  ! no conversion needed
                  !
               end if
            end if
            !
            ! Check validity of input data
            !
            do nm = 1, nmmax
               if (dims%celltype(nm) == 1) then
                  !
                  ! At an internal point the composition is important.
                  ! Check the values carefully before continuing.
                  !
                  do ised = 1, lsedtot
                     if (bodsed(ised, nm) < 0.0) then
                        write (message, '(a,i2,a,f15.2,a,a,a,i0,a,f15.2,f15.2,a)')  &
                            & 'Negative sediment thickness for fraction ', ised, ': ', bodsed(ised, nm), ' in file ', &
                            & trim(flsdbd(ised)), ' at nm=', nm, ' (x, y = ', dims%xz(nm), dims%yz(nm), ')'
                        call mess(LEVEL_ERROR, trim(message))
                        error = .true.
                        return
                     end if
                  end do
               elseif (dims%celltype(nm) == -1) then
                  !
                  ! At a ghost point the composition is also important
                  ! since it determines the fractions and hence the
                  ! the grain sizes and transport rates. We don't need
                  ! to raise an error since the owning partition will do
                  ! so and because of complications with open boundaries
                  ! located in ghost areas.
                  !
                  do ised = 1, lsedtot
                     bodsed(ised, nm) = max(0.0_fp, bodsed(ised, nm))
                  end do
               elseif (dims%celltype(nm) == 2) then
                  !
                  ! At an open boundary the composition is also important
                  ! but if the input is not valid, mark the data as dummy data:
                  ! the data will be overwritten with data coming from the
                  ! neighbouring internal point.
                  !
                  err2 = .false.
                  do ised = 1, lsedtot
                     if (bodsed(ised, nm) < 0.0) err2 = .true.
                  end do
                  if (err2) then
                     !
                     ! set dummy flag
                     !
                     bodsed(1, nm) = -1.0
                  end if
               else
                  !
                  ! Point that will never be used: don't care about the values.
                  ! Just replace whatever was read by something valid.
                  !
                  do ised = 1, lsedtot
                     bodsed(ised, nm) = 0.0
                  end do
               end if
            end do
            !
            ! Copy BODSED data to open boundary points that have not
            ! yet been assigned valid data.
            !
            do ibnd = 1, size(dims%nmbnd, 1)
               nm = dims%nmbnd(ibnd, 1)
               if (bodsed(1, nm) < 0) then
                  nm2 = dims%nmbnd(ibnd, 2)
                  do ised = 1, lsedtot
                     bodsed(ised, nm) = bodsed(ised, nm2)
                  end do
               end if
            end do
            !
            ! Use BODSED: compute DPSED and as needed transfer information from BODSED to other arrays
            !
            call bedcomp_use_bodsed(morlyr)
         else
            !
            ! Create Initial Morphology branch in input tree
            !
            call tree_create("Initial Morphology", mor_ptr)
            !
            ! Put mor-file in input tree
            !
            call prop_file('ini', trim(flcomp), mor_ptr, istat)
            if (istat /= 0) then
               select case (istat)
               case (1)
                  call mess(LEVEL_ERROR, FILE_NOT_FOUND//trim(flcomp))
               case (3)
                  call mess(LEVEL_ERROR, PREMATURE_EOF//trim(flcomp))
               case default
                  call mess(LEVEL_ERROR, FILE_READ_ERROR//trim(flcomp))
               end select
               error = .true.
               return
            end if
            !
            ! Check version number of mor input file
            !
            versionstring = 'n.a.'
            call prop_get(mor_ptr, 'BedCompositionFileInformation', 'FileVersion', versionstring)
            if (trim(versionstring) == '01.00' .or. trim(versionstring) == '02.00') then
               !
               ! reset mass of sediment per fraction to zero
               !
               msed = 0.0_fp
               thlyr = 0.0_fp
               !
               ! allocate temporary array
               !
               ilyr = 0
               allocate (rtemp(nmlb:nmub, lsedtot), stat=istat)
               if (istat == 0) allocate (thtemp(nmlb:nmub), stat=istat)
               if (istat /= 0) then
                  call mess(LEVEL_ERROR, 'RdIniMorLyr: memory alloc error')
                  error = .true.
                  return
               end if
               !
               do i = 1, size(mor_ptr%child_nodes)
                  !
                  ! Does mor_ptr contain a child with name 'Layer' (converted to lower case)?
                  !
                  layer_ptr => mor_ptr%child_nodes(i)%node_ptr
                  parname = tree_get_name(layer_ptr)
                  call small(parname, len(parname))
                  if (trim(parname) /= 'layer') cycle
                  !
                  ! Increment ilyr, but do not exceed nlyr
                  !
                  ilyr = min(nlyr, ilyr + 1)
                  write (lundia, '(a,i0)') 'Layer ', ilyr
                  !
                  ! Initialize/reset the temporary array
                  !
                  rtemp = 0.0_fp
                  thtemp = 0.0_fp
                  !
                  ! Layer group found, scan it for the layer composition
                  !
                  layertype = ' '
                  call prop_get(layer_ptr, '*', 'Type', layertype)
                  call small(layertype, len(layertype))
                  txtput1 = '  '//'Type'
                  txtput3 = trim(layertype)
                  write (lundia, '(3a)') txtput1, ':', txtput3
                  if (layertype == ' ') then
                     !
                     ! no Type field found
                     !
                     write (message, '(a,i2,2a)') 'No type specified for layer ', ilyr, &
                                               & ' in file ', trim(flcomp)
                     call mess(LEVEL_ERROR, message)
                     error = .true.
                     return
                  elseif (layertype == 'mass fraction' .or. &
                        & layertype == 'volume fraction') then
                     !
                     ! mass or volume fraction and layer thickness specified
                     !
                     parname = 'Thick'
                     sedbed = rmissval
                     filename = ' '
                     call prop_get(layer_ptr, '*', parname, flcomp, is_float, sedbed, filename)
                     if (is_float) then
                        txtput1 = '  '//trim(parname)
                        write (lundia, '(2a,f0.3)') txtput1, ': ', sedbed
                        if (comparereal(sedbed, rmissval) == 0) then ! string was empty or key not found
                           write (message, '(a,i2,2a)')  &
                              & 'No value assigned to Thick for layer ', ilyr, ' in file ', trim(flcomp)
                           call mess(LEVEL_ERROR, message)
                           error = .true.
                           return
                        end if
                        do nm = 1, nmmax
                           thtemp(nm) = sedbed
                        end do
                     else
                        inquire (file=filename, exist=ex)
                        if (ex) then
                           txtput1 = '  '//trim(parname)
                           txtput3 = trim(filename)
                           write (lundia, '(3a)') txtput1, ':', txtput3
                           call depfil_stm(lundia, error, filename, fmttmp, &
                                         & thtemp, 1, 1, dims, message)
                           if (error) then
                              call mess(LEVEL_ERROR, message)
                              write (message, '(3a,i2,2a)')  &
                                  & 'Error reading thickness from ', trim(filename), &
                                  & ' for layer ', ilyr, ' in file ', trim(flcomp)
                              call mess(LEVEL_ERROR, message)
                              return
                           end if
                        else
                           write (message, '(3a,i2,2a)')  &
                              & 'File not found: "', trim(filename), '" assigned to Thick for layer ', ilyr, ' in file ', trim(flcomp)
                           call mess(LEVEL_ERROR, message)
                           error = .true.
                           return
                        end if
                     end if
                     !
                     anyfrac = .false.
                     totfrac = 0.0_fp
                     do ised = 1, lsedtot
                        !
                        ! Scan file for fractions
                        !
                        if (trim(versionstring) == '01.00') then
                           write (lstr, '(i10)') ised
                           length = 10
                           call remove_leading_spaces(lstr, length)
                           !
                           ! Keyword SedBed<i> may not be used when layertype is fraction
                           !
                           parname = 'SedBed'//trim(lstr)
                           filename = ' '
                           call prop_get(layer_ptr, '*', parname, filename)
                           if (filename /= ' ') then
                              write (message, '(7a,i2,2a)')  &
                                  & 'Use Fraction', trim(lstr), ' instead of SedBed', &
                                  & trim(lstr), ' for ', trim(layertype), ' layer ', &
                                  & ilyr, ' in file ', trim(flcomp)
                              call mess(LEVEL_ERROR, message)
                              error = .true.
                              return
                           end if
                           !
                           parname = 'Fraction'//trim(lstr)
                        else
                           parname = namsed(ised)
                        end if
                        !
                        filename = ' '
                        fraction = rmissval
                        call prop_get(layer_ptr, '*', parname, flcomp, is_float, fraction, filename)
                        if (is_float) then
                           !
                           ! Constant fraction
                           !
                           txtput1 = '  '//trim(parname)
                           write (lundia, '(2a,f0.3)') txtput1, ': ', fraction
                           if (comparereal(fraction, rmissval) == 0) then
                              fraction = 0.0_fp
                           else
                              anyfrac = .true.
                           end if
                           do nm = 1, nmmax
                              rtemp(nm, ised) = fraction
                           end do
                        else
                           inquire (file=filename, exist=ex)
                           if (ex) then
                              !
                              ! Spatially varying fraction
                              !
                              anyfrac = .true.
                              txtput1 = '  '//trim(parname)
                              txtput3 = trim(filename)
                              write (lundia, '(3a)') txtput1, ':', txtput3
                              call depfil_stm(lundia, error, filename, fmttmp, &
                                            & rtemp(nmlb, ised), 1, 1, dims, message)
                              if (error) then
                                 call mess(LEVEL_ERROR, message)
                                 write (message, '(a,i2,3a,i2,2a)')  &
                                     & 'Error reading fraction ', ised, 'from ', &
                                     & trim(filename), ' for layer ', ilyr, ' in file ', &
                                     & trim(flcomp)
                                 call mess(LEVEL_ERROR, message)
                                 return
                              end if
                           else
                              write (message, '(7a,i2,2a)')  &
                                 & 'File not found: "', trim(filename), '" assigned to ', trim(parname), ' of ', trim(layertype), ' layer ', ilyr, ' in file ', trim(flcomp)
                              call mess(LEVEL_ERROR, message)
                              error = .true.
                              return
                           end if
                        end if
                     end do
                     !
                     ! Check if we have found any information that makes sense.
                     !
                     if (.not. anyfrac) then
                        write (message, '(a,i2,2a)')  &
                            & 'No data found for any sediment fraction in the data block of layer ', ilyr, &
                            & ' in file ', trim(flcomp)
                        call mess(LEVEL_ERROR, message)
                        error = .true.
                        return
                     end if
                     !
                     ! Check validity of input data.
                     !
                     do nm = 1, nmmax
                        if (dims%celltype(nm) == 1) then
                           !
                           ! At an internal point the composition of all layers is important.
                           ! Check the values carefully before continuing.
                           !
                           if (thtemp(nm) < 0.0_fp) then
                              write (message, '(a,i2,3a,i0,a,f15.2,f15.2,a)')  &
                                  & 'Negative sediment thickness specified for layer ', &
                                  & ilyr, ' in file ', trim(flcomp), ' at nm=', nm, ' (x, y = ', dims%xz(nm), dims%yz(nm), ')'
                              call mess(LEVEL_ERROR, message)
                              error = .true.
                              return
                           end if
                           totfrac = 0.0_fp
                           do ised = 1, lsedtot
                              if (rtemp(nm, ised) < 0.0_fp) then
                                 write (message, '(2a,i2,a,i2,3a,i0,a,f15.2,f15.2,a)')  &
                                     & 'Negative ', trim(layertype), ised, ' in layer ', &
                                     & ilyr, ' in file ', trim(flcomp), ' at nm=', nm, ' (x, y = ', dims%xz(nm), dims%yz(nm), ')'
                                 call mess(LEVEL_ERROR, message)
                                 error = .true.
                                 return
                              elseif (rtemp(nm, ised) > 1.0_fp) then
                                 write (message, '(a,i2,a,i2,3a,i0,a,f15.2,f15.2,a)')  &
                                     & trim(layertype), ised, ' bigger than 1 in layer ', &
                                     & ilyr, ' in file ', trim(flcomp), ' at nm=', nm, ' (x, y = ', dims%xz(nm), dims%yz(nm), ')'
                                 call mess(LEVEL_ERROR, message)
                                 error = .true.
                                 return
                              end if
                              totfrac = totfrac + rtemp(nm, ised)
                           end do
                           if (abs(totfrac - 1.0_fp) > 1e-4_fp) then
                              write (message, '(3a,i2,3a,i0,a,f15.2,f15.2,a)')  &
                                  & 'Sum of ', trim(layertype), ' not equal to 1 in layer ', &
                                  & ilyr, ' in file ', trim(flcomp), ' at nm=', nm, ' (x, y = ', dims%xz(nm), dims%yz(nm), ')'
                              call mess(LEVEL_ERROR, message)
                              error = .true.
                              return
                           else
                              totfrac = 0.0_fp
                              do ised = 1, lsedtot - 1
                                 totfrac = totfrac + rtemp(nm, ised)
                              end do
                              rtemp(nm, lsedtot) = 1.0_fp - totfrac
                           end if
                        elseif (dims%celltype(nm) == -1) then
                           !
                           ! At a ghost point the composition is also important
                           ! since it determines the fractions and hence the
                           ! the grain sizes and transport rates. We don't need
                           ! to raise an error since the owning partition will do
                           ! so and because of complications with open boundaries
                           ! located in ghost areas. However, we still need to
                           ! process it just like an internal point.
                           !
                           ! Arguments: The bed stratigraphy provides critical fraction information
                           !            which we don't want to exchange.
                           !            Open boundaries in ghost cell area cannot be distinguished
                           !            and may not have valid data.
                           !            The other partition will raise errors if necessary.
                           !
                           thtemp(nm) = max(0.0_fp, thtemp(nm))
                           totfrac = 0.0_fp
                           do ised = 1, lsedtot - 1
                              rtemp(nm, ised) = max(0.0_fp, min(rtemp(nm, ised), 1.0_fp - totfrac))
                              totfrac = totfrac + rtemp(nm, ised)
                           end do
                           rtemp(nm, lsedtot) = 1.0_fp - totfrac
                        elseif (dims%celltype(nm) == 2 .and. ilyr == 1) then
                           !
                           ! At an open boundary only the composition of the transport layer
                           ! is important. If it is not valid, mark the data as dummy data:
                           ! the data will be overwritten with data coming from the neighbouring
                           ! internal point.
                           !
                           totfrac = 0.0_fp
                           err2 = .false.
                           do ised = 1, lsedtot
                              if (rtemp(nm, ised) < 0.0_fp .or. rtemp(nm, ised) > 1.0_fp) err2 = .true.
                              totfrac = totfrac + rtemp(nm, ised)
                           end do
                           if (comparereal(totfrac, 1.0_fp) /= 0) err2 = .true.
                           if (thtemp(nm) < 0.0_fp) err2 = .true.
                           if (err2) then
                              !
                              ! dummy
                              !
                              rtemp(nm, 1) = -1.0_fp
                           end if
                        else
                           !
                           ! Point/layer that will never be used: don't care about the
                           ! values. Just replace whatever was read by something valid.
                           !
                           do ised = 1, lsedtot
                              rtemp(nm, ised) = 0.0_fp
                           end do
                           thtemp(nm) = 0.0_fp
                        end if
                     end do
                     !
                     ! Copy RTEMP data to open boundary points that have not
                     ! yet been assigned valid data.
                     !
                     do ibnd = 1, size(dims%nmbnd, 1)
                        nm = dims%nmbnd(ibnd, 1)
                        nm2 = dims%nmbnd(ibnd, 2)
                        do ised = 1, lsedtot
                           rtemp(nm, ised) = rtemp(nm2, ised)
                        end do
                        thtemp(nm) = thtemp(nm2)
                     end do
                     !
                     ! convert mass fractions into volume fractions
                     !
                     if (iporosity == POROS_IN_DENSITY) then
                        if (layertype == 'mass fraction') then
                           do nm = 1, nmmax
                              cdrybavg = 0.0_fp
                              do ised = 1, lsedtot
                                 cdrybavg = cdrybavg + rtemp(nm, ised) / cdryb(ised)
                              end do
                              if (cdrybavg > 0.0_fp) then
                                 cdrybavg = max(cdrybavg, 1.0e-8_fp)
                                 cdrybavg = 1.0_fp / cdrybavg
                                 do ised = 1, lsedtot
                                    rtemp(nm, ised) = rtemp(nm, ised) * cdrybavg / cdryb(ised)
                                 end do
                              end if
                           end do
                        end if
                        !
                        ! add thicknesses in lyrfrac
                        !
                        do nm = 1, nmmax
                           do ised = 1, lsedtot
                              msed(ised, ilyr, nm) = msed(ised, ilyr, nm) + rtemp(nm, ised) * thtemp(nm) * cdryb(ised)
                           end do
                           thlyr(ilyr, nm) = thlyr(ilyr, nm) + thtemp(nm)
                        end do
                     else
                        if (layertype == 'volume fraction') then
                           do nm = 1, nmmax
                              mfracsum = 0.0_fp
                              do ised = 1, lsedtot
                                 mfrac(ised) = rtemp(nm, ised) * rhosol(ised)
                                 mfracsum = mfracsum + mfrac(ised)
                              end do
                              do ised = 1, lsedtot
                                 mfrac(ised) = mfrac(ised) / mfracsum
                              end do
                              !
                              call getporosity(morlyr, mfrac, poros)
                              svf = 1.0_fp - poros
                              !
                              do ised = 1, lsedtot
                                 msed(ised, ilyr, nm) = msed(ised, ilyr, nm) + rtemp(nm, ised) * thtemp(nm) * rhosol(ised) * svf
                              end do
                              thick = thlyr(ilyr, nm) + thtemp(nm)
                              svfrac(ilyr, nm) = (thlyr(ilyr, nm) * svfrac(ilyr, nm) + thtemp(nm) * svf) / thick
                              thlyr(ilyr, nm) = thick
                           end do
                        else ! layertype == 'mass fraction'
                           do nm = 1, nmmax
                              vfracsum = 0.0_fp
                              do ised = 1, lsedtot
                                 mfrac(ised) = rtemp(nm, ised)
                                 rtemp(nm, ised) = rtemp(nm, ised) / rhosol(ised)
                                 vfracsum = vfracsum + rtemp(nm, ised)
                              end do
                              do ised = 1, lsedtot
                                 rtemp(nm, ised) = rtemp(nm, ised) / vfracsum
                              end do
                              !
                              call getporosity(morlyr, mfrac, poros)
                              svf = 1.0_fp - poros
                              !
                              do ised = 1, lsedtot
                                 msed(ised, ilyr, nm) = msed(ised, ilyr, nm) + rtemp(nm, ised) * thtemp(nm) * rhosol(ised) * svf
                              end do
                              thick = thlyr(ilyr, nm) + thtemp(nm)
                              svfrac(ilyr, nm) = (thlyr(ilyr, nm) * svfrac(ilyr, nm) + thtemp(nm) * svf) / thick
                              thlyr(ilyr, nm) = thick
                           end do
                        end if
                     end if
                     !
                  elseif (layertype == 'sediment mass' .or. &
                        & layertype == 'sediment thickness') then
                     !
                     ! sediment mass as specified in sediment input file
                     !
                     anysedbed = .false.
                     do ised = 1, lsedtot
                        !
                        ! Scan file for sediment masses
                        !
                        if (trim(versionstring) == '01.00') then
                           write (lstr, '(i10)') ised
                           length = 10
                           call remove_leading_spaces(lstr, length)
                           !
                           ! Keyword Fraction<i> may not be used when layertype is sediment
                           !
                           parname = 'Fraction'//trim(lstr)
                           filename = ' '
                           call prop_get(layer_ptr, '*', parname, filename)
                           if (filename /= ' ') then
                              write (message, '(7a,i2,2a)')  &
                                  & 'Use SedBed', trim(lstr), ' instead of Fraction', &
                                  & trim(lstr), ' for ', trim(layertype), ' layer ', &
                                  & ilyr, ' in file ', trim(flcomp)
                              call mess(LEVEL_ERROR, message)
                              error = .true.
                              return
                           end if
                           !
                           parname = 'SedBed'//trim(lstr)
                        else
                           parname = namsed(ised)
                        end if
                        !
                        filename = ' '
                        sedbed = rmissval
                        call prop_get(layer_ptr, '*', parname, flcomp, is_float, sedbed, filename)
                        txtput1 = '  '//trim(parname)
                        write (lundia, '(2a,f0.3)') txtput1, ': ', sedbed
                        if (is_float) then
                           !
                           ! Constant thickness or mass
                           !
                           if (comparereal(sedbed, rmissval) == 0) then
                              sedbed = 0.0_fp
                           elseif (sedbed < 0.0_fp) then
                              write (message, '(a,e12.4,5a,i2,3a)')  &
                                  & 'Invalid value ', sedbed, ' for ', trim(parname), &
                                  & ' of ', trim(layertype), ' layer ', &
                                  & ilyr, ' in file ', trim(flcomp), &
                                  & ' Positive value required.'
                              call mess(LEVEL_ERROR, message)
                              error = .true.
                              return
                           else
                              anysedbed = .true.
                           end if
                           do nm = 1, nmmax
                              rtemp(nm, ised) = sedbed
                           end do
                        else
                           !
                           ! Spatially varying thickness or mass
                           !
                           anysedbed = .true.
                           txtput1 = '  '//trim(parname)
                           txtput3 = trim(filename)
                           write (lundia, '(3a)') txtput1, ':', txtput3
                           call depfil_stm(lundia, error, filename, fmttmp, &
                                         & rtemp(nmlb, ised), 1, 1, dims, message)
                           if (error) then
                              call mess(LEVEL_ERROR, message)
                              write (message, '(5a,i2,2a)')  &
                                  & 'Error reading ', layertype, '  from ', trim(filename), &
                                  & ' for layer ', ilyr, ' in file ', trim(flcomp)
                              call mess(LEVEL_ERROR, message)
                              return
                           end if
                        end if
                     end do
                     !
                     ! Check if we have found any information that makes sense.
                     !
                     if (.not. anysedbed) then
                        write (message, '(a,i2,2a)')  &
                            & 'No data found for any sediment fraction in the data block of layer ', ilyr, &
                            & ' in file ', trim(flcomp)
                        call mess(LEVEL_ERROR, message)
                        error = .true.
                        return
                     end if
                     !
                     ! Check validity of input data.
                     !
                     do nm = 1, nmmax
                        if (dims%celltype(nm) == 1) then
                           !
                           ! At an internal point the composition of all layers is important.
                           ! Check the values carefully before continuing.
                           !
                           do ised = 1, lsedtot
                              if (rtemp(nm, ised) < 0.0_fp) then
                                 write (message, '(2a,i2,a,i2,3a,i0,a,f15.2,f15.2,a)')  &
                                     & 'Negative ', trim(layertype), ised, ' in layer ', &
                                     & ilyr, ' in file ', trim(flcomp), ' at nm=', nm, ' (x, y = ', dims%xz(nm), dims%yz(nm), ')'
                                 call mess(LEVEL_ERROR, message)
                                 error = .true.
                                 return
                              end if
                           end do
                        elseif (dims%celltype(nm) == -1) then
                           !
                           ! At a ghost point the composition is also important
                           ! since it determines the fractions and hence the
                           ! the grain sizes and transport rates. We don't need
                           ! to raise an error since the owning partition will do
                           ! so and because of complications with open boundaries
                           ! located in ghost areas.
                           !
                           do ised = 1, lsedtot
                              rtemp(nm, ised) = max(0.0_fp, rtemp(nm, ised))
                           end do
                        elseif (dims%celltype(nm) == 2 .and. ilyr == 1) then
                           !
                           ! At an open boundary only the composition of the transport layer
                           ! is important. If it is not valid, mark the data as dummy data:
                           ! the data will be overwritten with data coming from the neighbouring
                           ! internal point.
                           !
                           err2 = .false.
                           do ised = 1, lsedtot
                              if (rtemp(nm, ised) < 0.0_fp) err2 = .true.
                           end do
                           if (err2) then
                              !
                              ! dummy
                              !
                              rtemp(nm, 1) = -1.0_fp
                           end if
                        else
                           !
                           ! Point/layer that will never be used: don't care about the
                           ! values. Just replace whatever was read by something valid.
                           !
                           do ised = 1, lsedtot
                              rtemp(nm, ised) = 0.0_fp
                           end do
                        end if
                     end do
                     !
                     ! Copy RTEMP data to open boundary points that have not
                     ! yet been assigned valid data.
                     !
                     do ibnd = 1, size(dims%nmbnd, 1)
                        nm = dims%nmbnd(ibnd, 1)
                        nm2 = dims%nmbnd(ibnd, 2)
                        do ised = 1, lsedtot
                           rtemp(nm, ised) = rtemp(nm2, ised)
                        end do
                     end do
                     !
                     ! convert sediment mass to sediment thickness
                     !
                     if (iporosity == POROS_IN_DENSITY) then
                        if (layertype == 'sediment thickness') then
                           do ised = 1, lsedtot
                              do nm = 1, nmmax
                                 rtemp(nm, ised) = rtemp(nm, ised) * cdryb(ised)
                              end do
                           end do
                        end if
                        !
                        ! add masses in msed and thicknesses in thlyr
                        !
                        do ised = 1, lsedtot
                           do nm = 1, nmmax
                              msed(ised, ilyr, nm) = msed(ised, ilyr, nm) + rtemp(nm, ised)
                              thlyr(ilyr, nm) = thlyr(ilyr, nm) + rtemp(nm, ised) / cdryb(ised)
                           end do
                        end do
                     else
                        if (layertype == 'sediment thickness') then
                           do nm = 1, nmmax
                              mfracsum = 0.0_fp
                              do ised = 1, lsedtot
                                 mfrac(ised) = rtemp(nm, ised) * rhosol(ised)
                                 mfracsum = mfracsum + mfrac(ised)
                              end do
                              if (mfracsum > 0.0_fp) then
                                 do ised = 1, lsedtot
                                    mfrac(ised) = mfrac(ised) / mfracsum
                                 end do
                                 !
                                 call getporosity(morlyr, mfrac, poros)
                                 svf = 1.0_fp - poros
                              else
                                 svf = 1.0_fp
                              end if
                              !
                              thtemp(nm) = 0.0_fp
                              do ised = 1, lsedtot
                                 msed(ised, ilyr, nm) = msed(ised, ilyr, nm) + rtemp(nm, ised) * rhosol(ised) * svf
                                 thtemp(nm) = thtemp(nm) + rtemp(nm, ised)
                              end do
                              thick = thlyr(ilyr, nm) + thtemp(nm)
                              svfrac(ilyr, nm) = (thlyr(ilyr, nm) * svfrac(ilyr, nm) + thtemp(nm) * svf) / thick
                              thlyr(ilyr, nm) = thick
                           end do
                        else ! layertype == 'sediment mass'
                           !
                           ! add masses in msed and thicknesses in thlyr
                           !
                           do nm = 1, nmmax
                              vfracsum = 0.0_fp
                              do ised = 1, lsedtot
                                 mfrac(ised) = rtemp(nm, ised)
                                 rtemp(nm, ised) = rtemp(nm, ised) / rhosol(ised)
                                 vfracsum = vfracsum + rtemp(nm, ised)
                              end do
                              do ised = 1, lsedtot
                                 rtemp(nm, ised) = rtemp(nm, ised) / vfracsum
                              end do
                              !
                              thtemp(nm) = 0.0_fp
                              do ised = 1, lsedtot
                                 msed(ised, ilyr, nm) = msed(ised, ilyr, nm) + rtemp(nm, ised) * rhosol(ised) * svf
                                 thtemp(nm) = thtemp(nm) + rtemp(nm, ised)
                              end do
                              thick = thlyr(ilyr, nm) + thtemp(nm)
                              svfrac(ilyr, nm) = (thlyr(ilyr, nm) * svfrac(ilyr, nm) + thtemp(nm) * svf) / thick
                              thlyr(ilyr, nm) = thick
                           end do
                        end if
                     end if
                  else
                     write (message, '(3a,i2,2a)') 'Unknown layer type ''', &
                      & trim(layertype), ''' specified for layer ', ilyr, &
                      & ' in file ', trim(flcomp)
                     call mess(LEVEL_ERROR, message)
                     error = .true.
                     return
                  end if
                  !
                  ! Copy data to open boundary points
                  !
                  do ibnd = 1, size(dims%nmbnd, 1)
                     nm = dims%nmbnd(ibnd, 1)
                     nm2 = dims%nmbnd(ibnd, 2)
                     svfrac(ilyr, nm) = svfrac(ilyr, nm2)
                     thlyr(ilyr, nm) = thlyr(ilyr, nm2)
                     do ised = 1, lsedtot
                        msed(ised, ilyr, nm) = msed(ised, ilyr, nm2)
                     end do
                  end do
               end do
               !
               deallocate (rtemp, stat=istat)
               deallocate (thtemp, stat=istat)
               !
            else
               write (message, '(3a)') 'Invalid file version of ', trim(flcomp), '. Expecting [BedCompositionFileInformation] FileVersion = 01.00 or 02.00'
               call mess(LEVEL_ERROR, message)
               error = .true.
               return
            end if
         end if
         write (lundia, '(a)') '*** End of bed layer input'
         write (lundia, *)
      end if
   end subroutine rdinimorlyr

end module m_rdmorlyr
