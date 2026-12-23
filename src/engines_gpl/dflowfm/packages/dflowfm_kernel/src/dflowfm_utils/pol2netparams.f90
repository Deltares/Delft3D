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

module m_pol2netparams

   implicit none

   private

   public :: pol2netparams

contains

   !> get uniform curvilinear grid parameters in "makenet" from polygon
   subroutine pol2netparams()
      use precision, only: dp
      use m_makenet, only: angle, x0, y0, nrx, dx0, nry, dy0
      use m_polygon, only: npl, xpl, ypl
      use m_sferic, only: dg2rd, jsferic, ra, rd2dg
      use m_missing, only: dmiss
      use geometry_module, only: getdxdy

      real(kind=dp) :: ximin, ximax
      real(kind=dp) :: etamin, etamax
      real(kind=dp) :: xref, yref, Dx, Dy
      real(kind=dp) :: xi, eta, csa, sna

      integer :: i

      integer :: ierror ! error (1) or not (0)

      ierror = 0

!  check if polygon exists
      if (NPL < 3) then
         return
      end if

      ierror = 1

!  get reference point: first non-missing
      do i = 1, NPL
         if (xpl(i) /= DMISS .and. ypl(i) /= DMISS) then
            exit
         end if
      end do

!  check if point was found
      if (i > NPL) then
         goto 1234
      end if

      xref = xpl(i)
      yref = ypl(i)

      csa = cos(dg2rd * ANGLE)
      sna = sin(dg2rd * ANGLE)

!  get polygon min/max in rotated (xi,eta) coordinaes
      ximin = huge(1.0_dp)
      ximax = -ximin
      etamin = huge(1.0_dp)
      etamax = -etamin
      do i = 1, NPL
         if (xpl(i) /= DMISS) then
            call getdxdy(xref, yref, xpl(i), ypl(i), Dx, Dy, jsferic)
            xi = Dx * csa + Dy * sna
            eta = -Dx * sna + Dy * csa
            ximin = min(ximin, xi)
            ximax = max(ximax, xi)
            etamin = min(etamin, eta)
            etamax = max(etamax, eta)
         end if
      end do

!  get x0, y0, NRX, NRY
      Dx = ximin * csa - etamin * sna
      Dy = ximin * sna + etamin * csa
      if (jsferic == 1) then
         Dx = Dx / Ra * rd2dg
         Dy = Dy / (Ra * cos(yref * dg2rd)) * rd2dg
      end if
      x0 = xref + Dx
      y0 = yref + Dy

      NRX = ceiling((ximax - ximin) / DX0)
      NRY = ceiling((etamax - etamin) / DY0)

      ierror = 0
1234  continue

      return
   end subroutine pol2netparams

end module m_pol2netparams
