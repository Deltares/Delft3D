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

module m_setpillars

   implicit none

   private

   public :: setpillars

contains

   subroutine setpillars()
      use precision, only: dp
      use m_flowgeom, only: ndx, lnx, ba, wu, nd, acl
      use fm_external_forcings_data, only: pillars_collection, Cpil
      use m_vegetation, only: rnveg, diaveg, stemheight
      use gridoperations
      use m_pillars, only: pillar_type, PILLAR_DELFT3D_FLOWNODE, PILLAR_DELFT3D_FLOWLINK, PILLAR_VEGETATION_BAPTIST, PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK
      use m_crspath
      use m_crspath_on_flowgeom
      use unstruc_model, only: md_pillar_use_far_field_velocity
      use m_mathconstants, only: PI_HP
      use m_alloc, only: realloc

      integer :: i, j, k, L, Lf, La, m, n
      integer, dimension(:), allocatable :: npil
      real(kind=dp), dimension(:), allocatable :: cdeq !< combined pillar drag coefficient per cell or link 
      real(kind=dp), dimension(:,:), allocatable :: cdeq_blocked !< combined pillar drag coefficient per link considering cell blocked
      real(kind=dp), dimension(:), allocatable :: ba_pillar !< effective area of cell 
      real(kind=dp), dimension(:), allocatable :: wu_pillar !< effective width of link
      real(kind=dp), dimension(:,:), allocatable :: wu_blocked !< effective width of link considering cell blocked
      real(kind=dp) :: velocity_squared_correction_per_width !< correction factor for velocity squared per unit width to be used in pillar drag calculation
      integer, dimension(:), allocatable :: linktype
      integer :: nPath
      type(tcrspath), dimension(:), allocatable :: Path
      integer, dimension(:), allocatable :: idum

      if (allocated(Cpil)) then
         deallocate (Cpil)
      end if
      select case (pillar_type)
      case (PILLAR_DELFT3D_FLOWNODE)
         allocate (Cpil(ndx))
      case (PILLAR_DELFT3D_FLOWLINK, PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK)
         allocate (Cpil(lnx))
      end select

      if (allocated(idum)) then
         deallocate (idum)
      end if
      allocate (idum(1))
      idum = 0

      select case (pillar_type)
      case (PILLAR_VEGETATION_BAPTIST)
         if (allocated(cdeq)) then
            deallocate (cdeq)
         end if
         if (allocated(npil)) then
            deallocate (npil)
         end if
         allocate (cdeq(ndx))
         allocate (npil(ndx))
         cdeq = 0.0_dp
         npil = 0
         do m = 1, size(pillars_collection)
            do i = 1, pillars_collection(m)%np
               if (pillars_collection(m)%dia(i) == -999.0_dp .or. pillars_collection(m)%cd(i) == -999.0_dp) then
                  cycle
               end if
               call incells(pillars_collection(m)%xcor(i), pillars_collection(m)%ycor(i), j)
               if (j == 0) then
                  cycle
               end if
               rnveg(j) = rnveg(j) + pillars_collection(m)%dia(i)**2 * PI_HP * 0.25_dp / ba(j)
               cdeq(j) = cdeq(j) + pillars_collection(m)%cd(i) * pillars_collection(m)%dia(i)
               npil(j) = npil(j) + 1
            end do
         end do
         do j = 1, ndx
            if (npil(j) == 0) then
               cycle
            end if
            diaveg(j) = diaveg(j) + cdeq(j) / npil(j)
            stemheight(j) = huge(1.0_dp)
         end do
         deallocate (cdeq)
         deallocate (npil)

      case (PILLAR_DELFT3D_FLOWNODE) ! Delft3D implimentation, but modified version on flow cells
         if (allocated(ba_pillar)) then
            deallocate (ba_pillar)
         end if
         if (allocated(cdeq)) then
            deallocate (cdeq)
         end if
         allocate (ba_pillar(ndx))
         allocate (cdeq(ndx))
         do j = 1, ndx
            ba_pillar(j) = ba(j)
         end do
         cdeq = 0.0_dp
         do m = 1, size(pillars_collection)
            do i = 1, pillars_collection(m)%np
               if (pillars_collection(m)%dia(i) == -999.0_dp .or. pillars_collection(m)%cd(i) == -999.0_dp) then
                  cycle
               end if
               call incells(pillars_collection(m)%xcor(i), pillars_collection(m)%ycor(i), j)
               if (j == 0) then
                  cycle
               end if
               cdeq(j) = cdeq(j) + pillars_collection(m)%cd(i) * pillars_collection(m)%dia(i)
               ba_pillar(j) = ba_pillar(j) - pillars_collection(m)%dia(i)**2 * PI_HP * 0.25_dp
            end do
         end do
         Cpil = 0.0_dp
         do j = 1, ndx
            if (cdeq(j) == 0) then
               cycle
            end if
            if (ba_pillar(j) <= 0.0_dp) then
               Cpil(j) = huge(1.0_dp)
               cycle
            end if
            Cpil(j) = cdeq(j) * 0.25_dp / ba_pillar(j) * sqrt(ba(j) * PI_HP)
         end do
         deallocate (ba_pillar)
         deallocate (cdeq)

      case (PILLAR_DELFT3D_FLOWLINK) ! Based on D3D approach on flow links
         if (allocated(wu_pillar)) then
            deallocate (wu_pillar)
         end if
         if (allocated(cdeq)) then
            deallocate (cdeq)
         end if
         if (allocated(linktype)) then
            deallocate (linktype)
         end if
         allocate (wu_pillar(lnx))
         allocate (cdeq(lnx))
         allocate (linktype(lnx))
         linktype = 0
         wu_pillar = wu
         cdeq = 0.0_dp
         do m = 1, size(pillars_collection)
            call pol_to_flowlinks(pillars_collection(m)%xcor, pillars_collection(m)%ycor, pillars_collection(m)%xcor * 0.0_dp, pillars_collection(m)%np, nPath, Path)
            do n = 1, nPath
               call crspath_on_flowgeom(Path(n), 1, 0, 1, idum, 0, 1)
               do L = 1, Path(n)%lnx
                  Lf = Path(n)%ln(L)
                  La = abs(Lf)
                  linktype(La) = 1
               end do
            end do
            do i = 1, pillars_collection(m)%np
               if (pillars_collection(m)%dia(i) == -999.0_dp .or. pillars_collection(m)%cd(i) == -999.0_dp) then
                  cycle
               end if
               call incells(pillars_collection(m)%xcor(i), pillars_collection(m)%ycor(i), k)
               if (k == 0) then
                  cycle
               end if
               do L = 1, nd(k)%lnx
                  Lf = nd(k)%ln(L)
                  La = abs(Lf)
                  if (linktype(La) /= 1) then
                     cycle
                  end if
                  cdeq(La) = cdeq(La) + pillars_collection(m)%cd(i) * pillars_collection(m)%dia(i)
                  wu_pillar(La) = wu_pillar(La) - pillars_collection(m)%dia(i)
               end do
            end do
         end do
         Cpil = 0.0_dp
         do L = 1, lnx
            if (cdeq(L) == 0) then
               cycle
            end if
            if (wu_pillar(L) <= 0.0_dp) then
               Cpil(L) = huge(1.0_dp)
               cycle
            end if
            if (md_pillar_use_far_field_velocity == 1) then
               velocity_squared_correction_per_width = 1.0_dp / wu(L)
            else
               velocity_squared_correction_per_width = wu(L) / wu_pillar(L)**2
            end if
            Cpil(L) = cdeq(L) * 0.5_dp * velocity_squared_correction_per_width
         end do
         deallocate (wu_pillar)
         deallocate (cdeq)
         deallocate (linktype)
      case(PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK)
         call realloc (wu_pillar, lnx)
         call realloc (wu_blocked, lnx, 2)
         call realloc (cdeq, lnx)
         call realloc (cdeq_blocked, lnx, 2)
         cdeq_blocked = 0.0_dp
         wu_pillar = wu
         wu_blocked = 0.0_dp
         do m = 1, size(pillars_collection)
            do i = 1, pillars_collection(m)%np
               if (pillars_collection(m)%dia(i) == -999.0_dp .or. pillars_collection(m)%cd(i) == -999.0_dp) then
                  cycle
               end if
               call incells(pillars_collection(m)%xcor(i), pillars_collection(m)%ycor(i), j)
               if (j == 0) then
                  cycle
               end if
               do L = 1, nd(j)%lnx
                  Lf = nd(j)%ln(L)
                  if (Lf > 0) then
                     wu_blocked(Lf, 1) = wu_blocked(Lf, 1) + pillars_collection(m)%dia(i) 
                     cdeq_blocked(Lf, 1) = cdeq_blocked(Lf, 1) + pillars_collection(m)%cd(i) * pillars_collection(m)%dia(i) * (1.0_dp - acl(Lf))
                  else if (Lf < 0) then
                     La = abs(Lf)
                     wu_blocked(La, 2) = wu_blocked(La, 2) + pillars_collection(m)%dia(i) 
                     cdeq_blocked(La, 2) = cdeq_blocked(La, 2) + pillars_collection(m)%cd(i) * pillars_collection(m)%dia(i) * acl(La)
                  end if
               end do
            end do
         end do
         !
         ! combine cell based contributions at links 
         do L = 1, lnx
            cdeq(L) = cdeq_blocked(L, 1) + cdeq_blocked(L, 2)
            wu_pillar(L) = wu_pillar(L) - max(wu_blocked(L, 1), wu_blocked(L, 2))
         end do
         !
         Cpil = 0.0_dp
         do L = 1, lnx
            if (cdeq(L) == 0) then
               cycle
            end if
            if (wu_pillar(L) <= 0.0_dp) then
               Cpil(L) = huge(1.0_dp)
               cycle
            end if
            if (md_pillar_use_far_field_velocity == 1) then
               velocity_squared_correction_per_width = 1.0_dp / wu(L)
            else
               velocity_squared_correction_per_width = wu(L) / wu_pillar(L)**2
            end if
            Cpil(L) = cdeq(L) * 0.5_dp * velocity_squared_correction_per_width
         end do
         deallocate (wu_pillar)
         deallocate (cdeq)
         deallocate (wu_blocked)
         deallocate (cdeq_blocked)
      end select

   end subroutine setpillars

end module m_setpillars
