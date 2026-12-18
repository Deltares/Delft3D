module m_getustbcfuhi
   use m_getvanrijnwci
   use m_waveconst

   implicit none

contains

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
   !

   subroutine getustbcfuhi(LL, Lb, ustbLL, cfuhiLL, hdzb, z00, cfuhi3D) ! see Uittenbogaard's subroutine USTAR
      use precision, only: dp
      use m_getsoulsbywci, only: getsoulsbywci
      use m_flow, only: frcu, ifrcutp, hu, trsh_u1lb, ag, s1, u1, C9OF1, jaustarint, VON_KARMAN, z0ucur, v, jawave, flow_without_waves, jawavestokes, rhomean, modind, epsz0, taubu, taubxu, z0urou, jawavestreaming, ltop, adve, VISKIN, vicwwu, background_vertical_eddy_viscosity, jafrculin, frculin
      use m_get_ustwav, only: getustwav
      use m_get_czz0, only: getczz0
      use m_flowgeom, only: ln, dxi, csu, snu
      use m_flowtimes, only: dti
      use m_waves, only: ustokes, vstokes, wblt, jawavevellogprof, strlyrfac
      use m_waveconst, only: NO_WAVES, NO_STOKES_DRIFT, WAVE_STREAMING_OFF
      use m_sediment, only: stm_included
      use m_flowtimes, only: dts
      use m_filez, only: error
      use m_mathconstants, only: ee

      implicit none
      integer, intent(in) :: LL, Lb
      real(kind=dp), intent(out) :: ustbLL, cfuhiLL, hdzb, z00
      real(kind=dp), intent(out) :: cfuhi3D ! 3D bedfriction coeffient, advi(Lb) = advi(Lb) + cfuhi3D

      integer :: friction_type, L
      real(kind=dp) :: frcn, sqcf, cz, umod, u1Lb, gsx, ustw2, ustc2, fw, cdrag, abscos, dfuc, costu
      real(kind=dp) :: taubpuLL ! taubpu = umod*ag/C2 or ypar*(taucur+tauwav)/rho/umod or ustar*ustar/u
      real(kind=dp) :: taubxuLL ! taubxu = ymxpar*(taucur+tauwav)

      real(kind=dp) :: csw, snw ! wave direction cosines
      real(kind=dp) :: Dfu, Dfu0, Dfu1, htop ! wave dissipation by bed friction, / (rhomean*c*deltau)
      real(kind=dp) :: deltau ! wave dissipation layer thickness
      real(kind=dp) :: u2dh
      real(kind=dp) :: z0urouL, rhoL, uorbu
      real(kind=dp) :: umodeps
      real(kind=dp) :: z0log, depth, eta, logfac
      real(kind=dp) :: zbot, dzu

      integer :: nit, nitm = 100
      real(kind=dp) :: r, rv = 123.8_dp, e = 8.84_dp, eps = 1.0e-2_dp
      real(kind=dp) :: s, sd, er, ers, dzb, uu, vv
      real(kind=dp) :: cphi, sphi
      real(kind=dp) :: fsqrtt = sqrt(2.0_dp)
      real(kind=dp) :: slfacdeltau

      cfuhi3D = 0.0_dp
      ustbLL = 0.0_dp
      cfuhiLL = 0.0_dp
      hdzb = 0.0_dp
      z00 = 0.0_dp
      cz = 0.0_dp
      nit = 0
      gsx = 0.0_dp

      umodeps = 1.0e-4_dp

      frcn = frcu(LL)
      if (frcn == 0.0_dp) then
         return
      end if
      friction_type = ifrcutp(LL)

      if (hu(LL) < trsh_u1Lb) then
         gsx = ag * (s1(ln(2, LL)) - s1(ln(1, LL))) * dxi(LL)
      end if

      u1Lb = u1(Lb)

10    continue

      if (friction_type < 10) then
         if (frcn > 0.0_dp) then
            call getczz0(hu(LL), frcn, friction_type, cz, z00)

            hdzb = 0.5_dp * hu(Lb) + C9OF1 * z00 ! half bottom layer plus 9z0

            if (z00 > 0.0_dp) then

               if (jaustarint == 0) then
                  ! sqcf = VON_KARMAN/log(C9OF1 + hdzb/z00)            ! till 012015
                  sqcf = VON_KARMAN / log(hdzb / z00)
               else if (jaustarint == 1) then ! Yoeri 2014 long time default for jaustarint == 1
                  dzb = hu(Lb) + C9OF1 * z00
                  sqcf = VON_KARMAN / (log(dzb / z00) - 1.0_dp)
               else if (jaustarint == 2) then ! remobilised through jaustarint == 2, good convergence
                  dzb = hu(Lb) / ee + C9OF1 * z00
                  sqcf = VON_KARMAN / (log(dzb / z00))
               else if (jaustarint == 3) then ! Delft3D
                  hdzb = 0.5_dp * hu(Lb) + z00
                  sqcf = VON_KARMAN / (log(1.0_dp + 0.5_dp * hu(Lb) / z00))
               else if (jaustarint == 4) then
                  !hdzb  = 0.5_dp*hu(Lb)     + C9OF1*z00/0.65_dp
                  dzb = hu(Lb) / ee + C9OF1 * z00 * 0.66_dp
                  sqcf = VON_KARMAN / (log(dzb / z00))
               else if (jaustarint == 5) then
                  dzb = hu(Lb)
                  sqcf = VON_KARMAN / ((1.0_dp + C9OF1 * z00 / dzb) * log(dzb / z00 + C9OF1) - C9OF1 * z00 / dzb * log(C9OF1) - 1.0_dp)
               end if
               z0ucur(LL) = z00
            else
               sqcf = 0.0_dp
            end if
         else
            hdzb = 0.5_dp * hu(Lb)
            sqcf = 0.0_dp
         end if

         umod = sqrt(u1Lb * u1Lb + v(Lb) * v(Lb))
         ! updated ustokes needed before conversion to eulerian velocities
         if (jawave > NO_WAVES .and. .not. flow_without_waves) then
            ! get ustar wave squared, fw and wavedirection cosines based upon Swart, ustokes
            call getustwav(LL, z00, fw, ustw2, csw, snw, Dfu, Dfuc, deltau, costu, uorbu)
            if (jawaveStokes > NO_STOKES_DRIFT) then
               umod = sqrt((u1Lb - ustokes(Lb)) * (u1Lb - ustokes(Lb)) + (v(Lb) - vstokes(Lb)) * (v(Lb) - vstokes(Lb)))
            end if
         end if

         if (umod == 0.0_dp) then ! from dry to wet
            umod = max(umodeps, dts * ag * dxi(LL) * min(abs(s1(ln(1, LL)) - s1(ln(2, LL))), 0.333333_dp * hu(LL)))
         else
            umod = max(umod, umodeps) ! 1d-6 for klopman     ! until 3D handled like 2D iterative loop , solves Roses problem: ust=1.1e-104 to the power 3 is underflow
         end if

         ustbLL = sqcf * umod ! ustar based upon bottom layer/layer integral velocity

         if (jawave > NO_WAVES .and. .not. flow_without_waves) then
            rhoL = rhomean ! for now
            if (ustw2 > 1.0e-8_dp) then
               !
               ! Virtual 2dh velocity, delft3d style
               if (LL == Lb) then ! take into account layer integral approach on bnd
                  u2dh = umod
               else
                  ! here we assume that z0/dzb is small and C9OF1==1, ie we use jaustarint==1 approach, cf 3D validation doc Mohamed
                  if (jawavevellogprof == 0) then
                     depth = hu(LL)
                     z0log = max(z00, epsz0)

                     if (ustbLL > 0.0_dp .and. depth > 0.0_dp) then
                        eta = C9OF1 * z0log / depth

                        logfac = (1.0_dp + eta) * &
                                 log(depth / z0log + C9OF1) - &
                                 eta * log(C9OF1) - 1.0_dp

                        u2dh = max(0.0_dp, ustbLL * logfac / VON_KARMAN)
                     else
                        u2dh = 0.0_dp
                     end if
                  else
                     ! use available depth-averaged u1, v
                     u2dh = sqrt((u1(LL) - ustokes(LL))**2 + &
                                 (v(LL) - vstokes(LL))**2)
                  end if
               end if
               !
               if (cz > 0.0_dp) then
                  cdrag = ag / (cz * cz)
                  !
                  ustc2 = cdrag * u2dh**2
               else
                  ustc2 = 0.0_dp
               end if
               !
               uu = u1Lb - ustokes(Lb)
               vv = v(Lb) - vstokes(Lb)
               !
               if (modind < 9 .and. modind > 0) then ! wave-current interaction Soulsby (1997), depth-averaged!
                  cphi = csw * csu(LL) + snw * snu(LL)
                  sphi = -csw * snu(LL) + snw * csu(LL)
                  abscos = abs(cphi * uu + sphi * vv) / umod
                  call getsoulsbywci(modind, ustc2, ustw2, fw, cdrag, umod, abscos, taubpuLL, taubxuLL)
               else if (modind == 9) then ! wave-current interaction van Rijn (2004)
                  call getvanrijnwci(LL, umod, u2dh, taubpuLL, z0urouL)
                  taubxuLL = rhoL * (ustc2 + ustw2) ! depth-averaged, see taubot
               elseif (modind == 10) then ! Ruessink 2001
                  if (cz > 0.0_dp) then
                     taubpuLL = cdrag * sqrt(umod**2 + (1.16_dp * uorbu * fsqrtt)**2)
                     taubxuLL = rhoL * (ustc2 + ustw2)
                  else
                     taubpuLL = 0.0_dp
                     taubxuLL = 0.0_dp
                  end if
               else if (modind == 0) then ! exception where you don't want wave influence on bed shear stress with jawave>0
                  if (sqcf > 0.0_dp) then
                     z0urouL = z00 ! no wave enhancement
                     taubpuLL = ustbLL * ustbLL / umod ! use flow ustar
                     taubxuLL = rhoL * taubpuLL * umod
                  else
                     z0urouL = epsz0
                     taubpuLL = 0.0_dp
                     taubxuLL = 0.0_dp
                  end if
               end if
               ustbLL = sqrt(umod * taubpuLL) ! taubpu = (g*U)/C**2 = tau/rho/u
               sqcf = max(sqcf, ustbLL / umod) ! waveps not needed, see umod = max(umod, 1d-5) line above
               !
               taubu(LL) = taubpuLL * rhoL * (u1Lb + ustokes(Lb)) ! bed shear stress for output. Plus ustokes!
               taubxu(LL) = taubxuLL
               !
               ! set wave enhanced z0 for turbulence and morphology
               if (sqcf > 0.0_dp) then
                  select case (jaustarint)
                  case (0)
                     z0urou(LL) = 0.5_dp * hu(Lb) / &
                                  (exp(VON_KARMAN / sqcf) - C9OF1)
                  case (3)
                     z0urou(LL) = 0.5_dp * hu(Lb) / &
                                  (exp(VON_KARMAN / sqcf) - 1.0_dp)
                  case default
                     z0urou(LL) = dzb * exp(-VON_KARMAN / sqcf - 1.0_dp) ! inverse of jaustarint == 1 above, updated ustar
                  end select
                  z0urou(LL) = min(z0urou(LL), 10.0_dp)
               else
                  z0urou(LL) = epsz0
               end if
               if (modind == 9 .or. modind == 0) then
                  z0urou(LL) = z0urouL
               end if
               z00 = z0urou(LL) ! wave enhanced z0 for turbulence
            else
               if (sqcf > 0.0_dp) then
                  ! taubu for too small wave case needs to be filled
                  z0urou(LL) = z00 ! just use current only z0
                  taubpuLL = ustbLL * ustbLL / umod ! use flow ustar
                  taubxuLL = rhoL * taubpuLL * umod
                  taubu(LL) = taubpuLL * rhoL * (u1Lb + ustokes(Lb))
                  taubxu(LL) = taubxuLL
               else
                  taubu(LL) = 0.0_dp
                  taubxu(LL) = 0.0_dp
                  z0urou(LL) = epsz0
               end if
            end if
            !
            if (stm_included) then
               wblt(LL) = deltau
            end if
            !
            ! Streaming below strlyrfac*deltau with linear distribution, see van Rijn 2011 p9.177
            ! Streaming acceleration decreases linearly from Dfuc at the bed
            ! to zero at slfacdeltau.
            if (jawavestreaming /= WAVE_STREAMING_OFF .and. deltau > 1.0e-4_dp) then
               slfacdeltau = min(hu(LL), strlyrfac * deltau)
               if (slfacdeltau > 0.0_dp) then
                  do L = Lb, Ltop(LL)
                     zbot = hu(L - 1)
                     dzu = hu(L) - zbot
                     if (dzu <= 0.0_dp) cycle
                     if (zbot >= slfacdeltau) exit
                     !
                     ! Upper boundary of the active part of this layer.
                     htop = min(hu(L), slfacdeltau)
                     !
                     ! Streaming acceleration at the lower and upper boundaries
                     ! of the active part.
                     Dfu0 = Dfuc * (1.0_dp - zbot / slfacdeltau)
                     Dfu1 = Dfuc * (1.0_dp - htop / slfacdeltau)
                     !
                     ! Average over the active interval, then account for the
                     ! fraction of the complete computational layer that is active.
                     adve(L) = adve(L) - 0.5_dp * (Dfu0 + Dfu1) * (htop - zbot) / dzu
                     !
                     if (hu(L) >= slfacdeltau) exit
                  end do
               end if

            end if
         end if ! end jawave

         cfuhiLL = sqcf * sqcf / hu(Lb) ! cfuhiLL   = g / (H.C.C) = (g.K.K) / (A.A)
         cfuhi3D = cfuhiLL * umod ! cfuhi3D = frc. contr. to diagonal

         if (jawave == NO_WAVES .or. flow_without_waves) then
            z0urou(LL) = z00 ! morfo, bedforms, trachytopes
         end if

      else if (friction_type == 10) then ! Hydraulically smooth, glass etc
         nit = 0
         u1Lb = u1(Lb)
         umod = sqrt(u1Lb * u1Lb + v(Lb) * v(Lb))
         if (jawave > NO_WAVES .and. .not. flow_without_waves) then
            call getustwav(LL, z00, fw, ustw2, csw, snw, Dfu, Dfuc, deltau, costu, uorbu) ! get ustar wave squared, fw and wavedirection cosines based upon Swart, ustokes
            ! strictly, not necessary as ust==0 for jawavestokes==0
            if (jawavestokes > NO_STOKES_DRIFT) then
               umod = sqrt((u1Lb - ustokes(Lb)) * (u1Lb - ustokes(Lb)) + (v(Lb) - vstokes(Lb)) * (v(Lb) - vstokes(Lb))) ! was ustokes(LL)
            end if
         end if

         r = umod * hu(Lb) / VISKIN ! Local re-number:
         r = max(r, 0.001_dp)
         er = e * r
         if (r < rv) then ! Viscous sublayer:
            s = sqrt(r)
         else

            s = 12.0_dp ! In log-layer; initial trial for s:
100         continue
            nit = nit + 1
            sd = s
            ers = max(er / sd, 1.0001_dp)
            s = log(ers) / VON_KARMAN

            if (nit >= nitm) then
               call error('***ERROR in USTAR: no convergence.', ' ', ' ')
            end if
            if (s > r) then
               call error('***ERROR in USTAR: S too large.', ' ', ' ')
            end if

            if (abs(sd - s) > (eps * s)) then
               go to 100 ! Convergence criterium:
            end if
         end if

         if (s > 0.0_dp) then
            sqcf = 1.0_dp / s
         else
            sqcf = 0.0_dp
         end if
         ustbLL = sqcf * umod ! ustar based upon bottom layer velocity
         cfuhiLL = sqcf * sqcf / hu(Lb)
         hdzb = 0.5_dp * hu(Lb)

         if (cfuhiLL > 100.0_dp) then
            nit = nit + 1
         end if

         !     advi(Lb) = advi(Lb) +  cfuhiLL*umod                        ! g / (H.C.C) = (g.K.K) / (A.A) travels in cfuhi
         cfuhi3D = cfuhiLL * umod

      else if (friction_type == 11) then ! Noslip

         !    advi(Lb) = advi(Lb) +  2.0_dp*(vicwwu(Lb)+uniform_horizontal_eddy_viscosity)/hu(Lb)**2
         cfuhi3D = 2.0_dp * (vicwwu(Lb) + background_vertical_eddy_viscosity%get(LL)) / hu(Lb)**2

      end if

      if (hu(LL) < trsh_u1Lb .and. abs(gsx) > 1.0e-3_dp .and. nit <= 3) then
         ! u1Lb = ( u1(Lb)*dti - adve(Lb) - gsx ) / (cfuhi3D + dti)
         u1Lb = (u1(Lb) * dti - gsx) / (cfuhi3D + dti)
         nit = nit + 1
         goto 10
      end if

      if (jafrculin > 0) then
         cfuhi3D = cfuhi3D + frculin(LL) / hu(Lb)
      end if

   end subroutine getustbcfuhi

end module m_getustbcfuhi
