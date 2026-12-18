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

module m_fixedweirfriction2d
   use m_getucxucynoweirs

   implicit none

contains

   subroutine fixedweirfriction2D(L, k1, k2, frL) ! frL of fixed weir
      use precision, only: dp
      use m_flowgeom, only: bob, bl, dx, csu, snu
      use m_flow, only: frcu, hu, epshu, fixedweirtopfrictcoef, dmiss, u1, v, ifrcutp, ag, fixedweirtopwidth, fixedweirtalud, hs
      use m_get_chezy, only: get_chezy
      use m_flowparameters, only: ifixedweirfrictscheme

      implicit none

      integer :: L
      real(kind=dp) :: frL

      integer :: k1, k2
      real(kind=dp) :: umod, uin, frLk1, frLk2, ucxk, ucyk, Cz, weirheight, weirlength, flatlength, a, ff

      if (frcu(L) == 0 .or. hu(L) < epshu) then
         frL = 0.0_dp
         return
      end if

      if (fixedweirtopfrictcoef /= dmiss) then ! standard friction on weirtop only
         Cz = get_chezy(hu(L), fixedweirtopfrictcoef, u1(L), v(L), ifrcutp(L))
      else
         Cz = get_chezy(hu(L), frcu(L), u1(L), v(L), ifrcutp(L))
      end if

      umod = sqrt(u1(L) * u1(L) + v(L) * v(L))
      frL = umod * ag / (Cz * Cz * hu(L)) ! on top of weir
      frLk1 = frL ! on side 1
      frLk2 = frL ! on side 2

      weirheight = max(0.0_dp, 0.5_dp * (bob(1, L) + bob(2, L)) - 0.5_dp * (bl(k1) + bl(k2)))
      weirlength = fixedweirtopwidth
      flatlength = max(weirlength, dx(L) - (weirlength + 2.0_dp * weirheight * fixedweirtalud))
      a = weirlength / (weirlength + flatlength)
          
      if (ifixedweirfrictscheme == 1) then ! simple bedlevel&velocity
         ! assumption + direct linearisation
         if (hs(k1) > 0.0_dp) then
            ff = min(1.0_dp, hu(L) / hs(k1))
            umod = sqrt(u1(L) * u1(L) * ff * ff + v(L) * v(L))
            Cz = get_chezy(hs(k1), frcu(L), u1(L), v(L), ifrcutp(L))
            frLk1 = umod * ff * ag / (Cz * Cz * hs(k1))
         end if

         if (hs(k2) > 0.0_dp) then
            ff = min(1.0_dp, hu(L) / hs(k2))
            umod = sqrt(u1(L) * u1(L) * ff * ff + v(L) * v(L))
            Cz = get_chezy(hs(k2), frcu(L), u1(L), v(L), ifrcutp(L))
            frLk2 = umod * ff * ag / (Cz * Cz * hs(k2))
         end if

         frL = a * frL + (1.0_dp - a) * ((frLk1 + frLk2) * 0.5_dp)

      else if (ifixedweirfrictscheme == 2) then ! Without weir like WAQUA

         if (hs(k1) > 0.0_dp) then
            ff = min(1.0_dp, hu(L) / hs(k1))
            umod = sqrt(u1(L) * u1(L) * ff * ff + v(L) * v(L))
            Cz = get_chezy(hs(k1), frcu(L), u1(L), v(L), ifrcutp(L))
            frLk1 = umod * ff * ag / (Cz * Cz * hs(k1))
         end if

         if (hs(k2) > 0.0_dp) then
            ff = min(1.0_dp, hu(L) / hs(k2))
            umod = sqrt(u1(L) * u1(L) * ff * ff + v(L) * v(L))
            Cz = get_chezy(hs(k2), frcu(L), u1(L), v(L), ifrcutp(L))
            frLk2 = umod * ff * ag / (Cz * Cz * hs(k2))
         end if

         frL = (frLk1 + frLk2) * 0.5_dp

      else if (ifixedweirfrictscheme == 3) then ! full undisturbed velocity reconstruction

         if (abs(u1(L)) > 0.1_dp) then

            if (hs(k1) > 0.0_dp) then
               call getucxucynoweirs(k1, ucxk, ucyk)
               umod = sqrt(ucxk * ucxk + ucyk * ucyk)
               uin = abs(ucxk * csu(L) + ucyk * snu(L))
               Cz = get_chezy(hs(k1), frcu(L), u1(L), v(L), ifrcutp(L))
               frLk1 = umod * uin * ag / (Cz * Cz * hs(k1) * u1(L))
            end if

            if (hs(k2) > 0.0_dp) then
               call getucxucynoweirs(k2, ucxk, ucyk)
               umod = sqrt(ucxk * ucxk + ucyk * ucyk)
               uin = abs(ucxk * csu(L) + ucyk * snu(L))
               Cz = get_chezy(hs(k2), frcu(L), u1(L), v(L), ifrcutp(L))
               frLk2 = umod * uin * ag / (Cz * Cz * hs(k2) * u1(L))
            end if

         end if

         frL = a * frL + (1.0_dp - a) * ((frLk1 + frLk2) * 0.5_dp)

      else if (ifixedweirfrictscheme == 4) then ! full undisturbed velocity reconstruction

         flatlength = max(weirlength, dx(L) - (weirlength + weirheight * fixedweirtalud))
         a = weirlength / (weirlength + flatlength)

         if (hs(k1) > 0.0_dp) then
            ff = min(1.0_dp, hu(L) / hs(k1))
            umod = sqrt(u1(L) * u1(L) * ff * ff + v(L) * v(L))
            Cz = get_chezy(hs(k1), frcu(L), u1(L), v(L), ifrcutp(L))
            frLk1 = umod * ff * ag / (Cz * Cz * hs(k1))
         end if

         if (hs(k2) > 0.0_dp) then
            ff = min(1.0_dp, hu(L) / hs(k2))
            umod = sqrt(u1(L) * u1(L) * ff * ff + v(L) * v(L))
            Cz = get_chezy(hs(k2), frcu(L), u1(L), v(L), ifrcutp(L))
            frLk2 = umod * ff * ag / (Cz * Cz * hs(k2))
         end if

         frL = a * frL + (1.0_dp - a) * ((frLk1 + frLk2) * 0.5_dp)

      end if

   end subroutine fixedweirfriction2D

end module m_fixedweirfriction2d
