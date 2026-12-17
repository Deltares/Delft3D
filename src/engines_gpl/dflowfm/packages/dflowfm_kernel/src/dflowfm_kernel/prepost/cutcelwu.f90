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

module m_cutcelwu
   use precision, only: dp
   use m_darean, only: darean
   use m_store_cutcellmasks, only: store_cutcellmasks
   use m_split_pol, only: split_pol
   use m_tpoly, only: tpoly

   implicit none

   private

   integer, parameter :: ibm_union_disconnected = -1
   !> Deepest ghost layer whose cells may lie in a small-cell merge region. Cells deeper than this are not allowed in the region.
   integer, parameter :: ibm_merge_max_ghost_level = 2

   public :: cutcelwu, cutcelwu_ibm_union, ibm_clip_mesh, ibm_install_clipped_mesh, t_ibm_clipped_mesh
   public :: ibm_build_mesh_metrics, cutcelwu_install_merged_mesh, cutcelwu_restore_unmerged_state

   !> Candidate cut geometry on the unchanged flow-cell and link numbering.
   type :: t_ibm_clipped_mesh
      type(tpoly), allocatable, dimension(:) :: wet_polygon !< Wet part of each physical cell, empty in solids.
      real(kind=dp), allocatable, dimension(:) :: area !< Cell storage area, including any area floor.
      real(kind=dp), allocatable, dimension(:) :: wet_area !< Geometric area, before the storage floor.
      real(kind=dp), allocatable, dimension(:) :: width !< Width of each flow link.
      logical, allocatable, dimension(:) :: cut !< Whether the bank cuts each physical cell.
   end type t_ibm_clipped_mesh

contains

   subroutine CUTCELWU(n12, jamasks, ipoly)
      use precision, only: dp
      use m_crosslinkpoly, only: crosslinkpoly
      use m_find_crossed_links_kdtree2, only: find_crossed_links_kdtree2, ITYPE_NETLINK, BOUNDARY_ALL
      use m_tekpolygon
      use m_netw
      use m_flowgeom
      use kdtree2Factory
      use m_missing, only: dmiss, jins
      use m_cutcells
      use messagehandling, only: LEVEL_INFO, LEVEL_ERROR, mess
      use m_polygon, only: NPL, xpl, ypl, zpl
      use geometry_module, only: dbpinpol, dbdistance
      use m_sferic, only: jsferic, jasfer3D
      use m_flow, only: numlimdt, numlimdt_baorg, baorgfracmin
      use m_flowparameters, only: immersed_boundary
      use m_immersed_boundary, only: ibm_state, ibm_wet_area_from_polygon
      use precision_basics, only: comparereal
      use m_readyy

      integer, intent(in) :: N12 ! 3: only mask nodes, 4: preparation for cut cells (set kfs), 5: actual cut cells (change wu, nd), 6: dry cells
      integer, intent(in) :: jamasks ! do not use masks (0), store masks (1), use stored masks (2)
      integer, intent(in) :: ipoly ! polygon number for masks

      integer :: ja, KMOD
      integer :: K, K1, K2, L, LL, N, NN, LF, IC, LLU, IN, KL, ninside
      integer, allocatable :: KNP(:)
      integer, allocatable :: ibm_link_cross_count(:)

      real(kind=dp) :: XM, YM, XXC(8), YYC(8), DAREA, DLENGTH, DLENMX
      real(kind=dp) :: cell_corner_x(4), cell_corner_y(4)
      real(kind=dp), allocatable :: ibm_link_cross_x(:), ibm_link_cross_y(:)
      real(kind=dp) :: snap_tol, solid_area, expected_wet_area, full_area, area_tolerance
      logical :: ibm_area_valid

      real(kind=dp), dimension(:), allocatable :: xmL, ymL ! intersection coordinates
      integer, dimension(:), allocatable :: Lmask ! link mask

      real(kind=dp) :: cx, cy, R2search, Area, cof0
      integer :: i, ip1, num, k_start, k_end, numsam, ierror
      integer :: jadelete
      integer :: jakdtree
      integer :: jasplitpol, numpolies, ip

      type(tpoly), dimension(:), allocatable :: pli_loc

      real(kind=dp), parameter :: dtol = 1.0e-8_dp
      real(kind=dp) :: xmin, xmax, ymin, ymax, cell_tol

      jakdtree = 1

      call READYY('CUTCELWU', 0.0_dp)

      IN = -1

!  write(6,"('cutcelwu:', I4)") 1

      if (jamasks == 0 .or. jamasks == 1) then
!    generate mask "kc"

         jasplitpol = 0
         numpolies = 1
         if (NPL > 100 .and. immersed_boundary /= 1) then
            call mess(LEVEL_INFO, 'splitting polygons...')
            call split_pol(2, 2, 100, 100)
            call mess(LEVEL_INFO, 'done')
            jasplitpol = 1
            call pol_to_tpoly(numpolies, pli_loc, keepExisting=.false.)
         end if

         if (n12 >= 4) then ! n12=3: mask nodes
            KC = 0
         end if

         do ip = 1, numpolies
            if (jasplitpol == 1) then
               NPL = 0
               call tpoly_to_pol(pli_loc, iselect=ip)
               in = -1
            end if

            if (jakdtree == 1) then
               !
               ! gravity point of polygon
               !
               Area = 0.0_dp
               cx = 0.0_dp
               cy = 0.0_dp
               num = 0
               do i = 1, NPL
                  ip1 = i + 1
                  if (ip1 > NPL) then
                     ip1 = ip1 - NPL
                  end if

                  if (xpl(ip1) == DMISS) then
                     cycle
                  end if
                  cof0 = xpl(i) * ypl(ip1) - xpl(ip1) * ypl(i)
                  Area = Area + cof0
                  cx = cx + (xpl(i) + xpl(ip1)) * cof0
                  cy = cy + (ypl(i) + ypl(ip1)) * cof0
                  num = num + 1
               end do
               area = area * 0.5_dp

               if (area == 0.0_dp) then
                  cycle
               end if

               cx = cx / area / 6.0_dp
               cy = cy / area / 6.0_dp
               !
               ! find the circumcircle
               !
               R2search = 0.0_dp
               do i = 1, npl - 1
                  R2search = max(R2search, dbdistance(xpl(i), ypl(i), cx, cy, jsferic, jasfer3D, dmiss)**2)
               end do

!           write(6,"('cutcelwu:', I4)") 2

               call make_queryvector_kdtree(treeglob, cx, cy, jsferic)
               numsam = kdtree2_r_count(treeglob%tree, treeglob%qv, R2search)

!           write(6,"('cutcelwu:', I4)") 3

               k_start = 1
               k_end = numsam
               if (numsam > 0) then
                  call realloc_results_kdtree(treeglob, numsam)
                  call kdtree2_n_nearest(treeglob%tree, treeglob%qv, numsam, treeglob%results)
                  call tekpolygon()
!              call qnerror(' ', ' ', ' ')
               end if

!           write(6,"('cutcelwu:', I4)") 4

               do k = k_start, k_end ! LOKAAL BINNEN BUITEN POLYGON, IN REKENGEBIED = 0
                  k1 = treeglob%results(k)%idx
                  if (kc(k1) /= 1) then
                     call DBPINPOL(xk(k1), yk(k1), IN, dmiss, jins, NPL, xpl, ypl, zpl)
                     KC(K1) = IN
                  end if
               end do

!           write(6,"('cutcelwu:', I4)") 5

        !!!
            else
               do K = 1, NUMK ! LOKAAL BINNEN BUITEN POLYGON, IN REKENGEBIED = 0
                  call DBPINPOL(XK(K), YK(K), IN, dmiss, jins, NPL, xpl, ypl, zpl)
                  KC(K) = IN
               end do
            end if

         end do

         if (jasplitpol == 1) then
            call restorepol()
            call dealloc_tpoly(pli_loc)
         end if

      else
!    use stored masks
         kc = 0
         do i = ik(ipoly), ik(ipoly + 1) - 1
            kc(jk(i)) = 1
         end do
      end if

      if (n12 >= 4) then ! 4, 5, or 6
         if (immersed_boundary == 1) then
            snap_tol = 1.0e-8_dp
            if (ibm_state%grid%dx > 0.0_dp .and. ibm_state%grid%dy > 0.0_dp) then
               snap_tol = 1.0e-8_dp * min(ibm_state%grid%dx, ibm_state%grid%dy)
            end if
            call ibm_snap_nodes_to_polygon(snap_tol)
            allocate (ibm_link_cross_count(numL), ibm_link_cross_x(numL), ibm_link_cross_y(numL))
            call ibm_find_crossed_links(ibm_link_cross_count, ibm_link_cross_x, ibm_link_cross_y, snap_tol, ierror)
            if (ierror /= 0) then
               call mess(LEVEL_ERROR, 'ImmersedBoundary=1 could not find polygon/link intersections.')
               deallocate (ibm_link_cross_count, ibm_link_cross_x, ibm_link_cross_y)
               call READYY('CUTCELWU', -1.0_dp)
               return
            end if
         end if

         allocate (KNP(NUMP))
         KNP = 0

         if (immersed_boundary == 1) then
            do N = 1, NUMP
               NN = netcell(N)%N
               do LL = 1, NN
                  L = netcell(N)%LIN(LL)
                  if (ibm_link_cross_count(L) > 0) then
                     KNP(N) = 1
                     exit
                  end if
               end do
               if (KNP(N) == 1) then
                  cycle
               end if

               xmin = huge(1.0_dp)
               xmax = -huge(1.0_dp)
               ymin = huge(1.0_dp)
               ymax = -huge(1.0_dp)
               do LL = 1, NN
                  K1 = netcell(N)%nod(LL)
                  xmin = min(xmin, xk(K1))
                  xmax = max(xmax, xk(K1))
                  ymin = min(ymin, yk(K1))
                  ymax = max(ymax, yk(K1))
               end do
               cell_tol = 1.0e-8_dp * min(xmax - xmin, ymax - ymin)
               do i = 1, NPL
                  if (comparereal(xpl(i), dmiss) == 0) then
                     cycle
                  end if
                  if (xpl(i) > xmin + cell_tol .and. xpl(i) < xmax - cell_tol .and. &
                      ypl(i) > ymin + cell_tol .and. ypl(i) < ymax - cell_tol) then
                     KNP(N) = 1
                     exit
                  end if
               end do
               if (KNP(N) == 0 .and. n12 == 5) then
                  ninside = 0
                  do LL = 1, NN
                     K1 = netcell(N)%nod(LL)
                     if (KC(K1) == 1) then
                        ninside = ninside + 1
                     end if
                  end do
                  if (ninside == NN) then
                     KNP(N) = 1
                  end if
               end if
            end do
         else
            do N = 1, NUMP
               NN = netcell(N)%N
               do K = 1, NN
                  K1 = NETCELL(N)%NOD(K)
                  if (KC(K1) == 1) then
                     KNP(N) = 1
                  end if
               end do
            end do
         end if

         KMOD = max(1, NUMP / 100)

         !  write(6,"('cutcelwu:', I4)") 6

         !  if ( jakdtree_cross.eq.1 ) then
         !     call find_intersecting_polysections()
         !  end if

         !  write(6,"('cutcelwu:', I4)") 7

         num = 0 !< number of netlink-polygon intersections

         if (jamasks == 1) then
            allocate (Lmask(numL))
            Lmask = 0
            allocate (xmL(numL))
            allocate (ymL(numL))
         end if

         do N = 1, NUMP

            if (mod(n, KMOD) == 0) then
               call READYY('CUTCELWU', real(n, kind=dp) / real(nump, kind=dp))
            end if

            if (KNP(N) == 1) then ! AT LEAST 1 POINT INSIDE POLYGON, SO CHECK CUTC

               NN = netcell(N)%N
               if (immersed_boundary == 1 .and. n12 == 5) then
                  ninside = 0
                  do LL = 1, NN
                     K1 = netcell(N)%nod(LL)
                     if (KC(K1) == 1) then
                        ninside = ninside + 1
                     end if
                  end do
                  if (ninside == 0) then
                     call mess(LEVEL_ERROR, &
                               'ImmersedBoundary=1: polygon is enclosed by flow cell ', N)
                     call READYY('CUTCELWU', -1.0_dp)
                     return
                  end if
               end if

               IC = 0
               do LL = 1, NN

                  L = netcell(N)%LIN(LL)

                  !IF (LNN (L) <= 1) THEN
                  !   CYCLE
                  !ELSE
                  !   IF (N12 == 5) LF  = LNE2LN(L)
                  !ENDIF

                  if (n12 /= 6) then ! 6: netgeom only
                     !             SPvdP: cell next to net boundary may be cut, and not necessarily at the boundary. So need to include boundary link too
                     Lf = lne2ln(L)
                  else
                     jadelete = 0
                  end if

                  LLU = LL + 1
                  if (LLU > NN) then
                     LLU = 1
                  end if
                  K1 = NETCELL(N)%NOD(LL)
                  K2 = NETCELL(N)%NOD(LLU)

                  if (immersed_boundary == 1) then
                     if (ibm_link_cross_count(L) > 1) then
                        call mess(LEVEL_ERROR, 'ImmersedBoundary=1: multiple polygon crossings on net link ', L)
                        ja = 0
                     else
                        ja = 0
                        if (ibm_link_cross_count(L) == 1) then
                           ja = 1
                           xm = ibm_link_cross_x(L)
                           ym = ibm_link_cross_y(L)
                        end if
                     end if
                  else if (jamasks == 0 .or. jamasks == 1) then
                     if (kc(kn(1, L)) == 1 .or. kc(kn(2, L)) == 1) then
                        call CROSSLINKPOLY(L, 0, 0, [0], [0], XM, YM, JA)
                     else
                        ja = 0
                     end if

                     !             if ( kc(kn(1,L)).ne.kc(kn(2,L)) .and. ja.eq.0 ) then
                     !                call qnerror('cutcelwu: error', ' ', ' ')
                     !             end if
                  else
                     !             use stored intersections
                     ja = 0
                     do i = idxL(L), idxL(L + 1) - 1
                        if (pdxL(i) == ipoly) then
                           ja = 1
                           xm = xdxL(i)
                           ym = ydxL(i)
                           exit
                        end if
                     end do
                  end if

                  if (JA == 1) then

                     if (jamasks == 1) then
                        !                store intersections with polygon
                        Lmask(L) = 1
                        xmL(L) = xm
                        ymL(L) = ym
                     end if

                     if (N12 == 5) then ! OP DEZE MANIER UITSTEL AANPASSING TOT NA DE WEGINGEN VAN LINK CENTER/CORNER WEIGHTS

                        if (KC(K1) == 1 .and. kc(k2) /= 1) then ! 1 OUTSIDE
                           IC = IC + 1
                           XXC(IC) = XM
                           YYC(IC) = YM
                           IC = IC + 1
                           XXC(IC) = XK(K2)
                           YYC(IC) = YK(K2)
                           if (Lf > 0) then
                              if (wu(LF) /= 0.0_dp) then
                                 WU(LF) = DBDISTANCE(XM, YM, XK(K2), YK(K2), jsferic, jasfer3D, dmiss)
                              end if
                           end if
                        else if (kc(k1) /= 1 .and. kc(k2) == 1) then
                           if (IC == 0) then
                              IC = IC + 1
                              XXC(IC) = XK(K1)
                              YYC(IC) = YK(K1)
                           end if
                           IC = IC + 1
                           XXC(IC) = XM
                           YYC(IC) = YM
                           if (Lf > 0) then
                              if (wu(LF) /= 0.0_dp) then
                                 WU(LF) = DBDISTANCE(XM, YM, XK(K1), YK(K1), jsferic, jasfer3D, dmiss)
                              end if
                           end if
                        else if (kc(k1) == 1 .and. kc(k2) == 1 .and. Lf > 0) then
                           wu(Lf) = 0.0_dp
                        end if
                     else if (N12 == 4) then
                        kfs(n) = 1 ! temporary cutcell flag, TO CHANGE LINKTOCENTER AND LINKTOCORNERSWEIGHTING FOR CUTCELLS
                     else if (n12 == 6) then
                        jadelete = 0
                        if (KC(K1) == 1 .and. kc(k2) /= 1) then ! 1 OUTSIDE
                           if (DBDISTANCE(XM, YM, XK(K2), YK(K2), jsferic, jasfer3D, dmiss) <= dtol) then
                              jadelete = 1
                           end if
                        else if (kc(k1) /= 1 .and. kc(k2) == 1) then
                           if (DBDISTANCE(XM, YM, XK(K1), YK(K1), jsferic, jasfer3D, dmiss) <= dtol) then
                              jadelete = 1
                           end if
                        else if (kc(k1) == 1 .and. kc(k2) == 1) then
                           jadelete = 1
                        end if
                        if (jadelete == 1) then
                           lnn(L) = -abs(lnn(L))
                        end if
                     end if

                  else
                     if (KC(K1) == 0 .and. KC(K2) == 0) then
                        if (N12 == 5) then
                           if (IC == 0) then
                              IC = IC + 1
                              XXC(IC) = XK(K1)
                              YYC(IC) = YK(K1)
                           end if
                           IC = IC + 1
                           XXC(IC) = XK(K2)
                           YYC(IC) = YK(K2)
                        end if
                     else if (N12 == 4) then
                        LNN(L) = 0
                     else if (n12 == 6) then
                        lnn(L) = -abs(lnn(L))
                     end if
                  end if

               end do

               if (N12 == 5 .and. immersed_boundary == 1) then
                  if (NN /= 4 .or. .not. allocated(ibm_state%ba_full) .or. N > size(ibm_state%ba_full)) then
                     call mess(LEVEL_ERROR, 'ImmersedBoundary=1: full Cartesian cell geometry is unavailable for cell ', N)
                     call READYY('CUTCELWU', -1.0_dp)
                     return
                  end if
                  do LL = 1, 4
                     K1 = netcell(N)%nod(LL)
                     cell_corner_x(LL) = xk(K1)
                     cell_corner_y(LL) = yk(K1)
                  end do
                  call ibm_wet_area_from_polygon(cell_corner_x, cell_corner_y, xpl(1:NPL), ypl(1:NPL), &
                                                 snap_tol, solid_area, ibm_area_valid)
                  if (.not. ibm_area_valid) then
                     call mess(LEVEL_ERROR, 'ImmersedBoundary=1: cannot independently clip polygon in flow cell ', N)
                     call READYY('CUTCELWU', -1.0_dp)
                     return
                  end if
                  full_area = ibm_state%ba_full(N)
                  area_tolerance = 1.0e-10_dp * full_area
                  if (solid_area > full_area + area_tolerance) then
                     call mess(LEVEL_ERROR, 'ImmersedBoundary=1: polygon area exceeds full area of flow cell ', N)
                     call READYY('CUTCELWU', -1.0_dp)
                     return
                  end if
                  expected_wet_area = max(0.0_dp, min(full_area, full_area - solid_area))
                  if (expected_wet_area <= area_tolerance) then
                     BA(N) = 0.0_dp
                     BAI(N) = 0.0_dp
                     do KL = 1, NN
                        L = abs(netcell(N)%lin(KL))
                        Lf = lne2ln(L)
                        if (Lf > 0) then
                           WU(Lf) = 0.0_dp
                        end if
                     end do
                     if (allocated(ND(N)%X)) then
                        deallocate (ND(N)%X)
                     end if
                     if (allocated(ND(N)%Y)) then
                        deallocate (ND(N)%Y)
                     end if
                     allocate (ND(N)%X(0), ND(N)%Y(0))
                     cycle
                  end if
                  if (expected_wet_area >= full_area - area_tolerance) then
                     cycle
                  end if
                  if (IC < 3) then
                     call mess(LEVEL_ERROR, 'ImmersedBoundary=1: unsupported disconnected cut geometry in flow cell ', N)
                     call READYY('CUTCELWU', -1.0_dp)
                     return
                  end if

                  call dAREAN(XXC, YYC, IC, DAREA, DLENGTH, DLENMX)
                  if (abs(DAREA - expected_wet_area) > area_tolerance) then
                     call mess(LEVEL_ERROR, 'ImmersedBoundary=1: cutcelwu area disagrees with polygon clipping in flow cell ', N)
                     call READYY('CUTCELWU', -1.0_dp)
                     return
                  end if
                  BA(N) = max(DAREA, Baorgfracmin * full_area)
                  BA(N) = max(BA(N), BAMIN)
                  deallocate (ND(N)%X, ND(N)%Y)
                  allocate (ND(N)%X(IC), ND(N)%Y(IC))
                  ND(N)%X(1:IC) = XXC(1:IC)
                  ND(N)%Y(1:IC) = YYC(1:IC)
               else if (N12 == 5 .and. IC > 0) then

                  call dAREAN(XXC, YYC, IC, DAREA, DLENGTH, DLENMX) ! AREA AND LENGTH OF POLYGON
                  if (numlimdt(n) <= numlimdt_baorg) then
                     BA(N) = max(DAREA, Baorgfracmin * ba(n))
                  end if
                  BA(N) = max(BA(N), BAMIN) ! ; BAI(N) = 1D0/BA(N)    ! BAI ZIT IN ADVECTIEWEGING
                  if (ic > 2) then
                     deallocate (ND(N)%X, ND(N)%Y)
                     allocate (ND(N)%X(IC), ND(N)%Y(IC))
                     ND(N)%X(1:IC) = XXC(1:IC)
                     ND(N)%Y(1:IC) = YYC(1:IC)
                  end if

               end if

               if (N12 == -5) then

                  if (IC < 3) then

                     do KL = 1, nd(n)%lnx
                        L = abs(nd(n)%ln(KL))
                        wu(L) = 0.0_dp
                     end do
                     ba(n) = 0.0_dp

                  else

                     call dAREAN(XXC, YYC, IC, DAREA, DLENGTH, DLENMX) ! AREA AND LENGTH OF POLYGON

                     if (DAREA / BA(n) < 0.05_dp) then
                        do KL = 1, nd(n)%lnx
                           L = abs(nd(n)%ln(KL))
                           wu(L) = 0.0_dp
                        end do
                        ba(n) = 0.0_dp
                     else
                        BA(N) = max(DAREA, BAMIN) ! ; BAI(N) = 1D0/BA(N)    ! BAI ZIT IN ADVECTIEWEGING
                        deallocate (ND(N)%X, ND(N)%Y)
                        allocate (ND(N)%X(IC), ND(N)%Y(IC))
                        ND(N)%X(1:IC) = XXC(1:IC)
                        ND(N)%Y(1:IC) = YYC(1:IC)
                     end if

                  end if

               end if
            end if

         end do
      end if

!  write(6,"('cutcelwu:', I4)") 8

!  if ( n12.eq.5 ) then
!!    SPvdP: disable flow-links that are associated to disabled net-links
!     do Lf=1,Lnx
!        L = abs(ln2lne(Lf))
!        if ( L.gt.0 ) then
!           if ( lnn(L).eq.0 ) then
!              wu(Lf) = 0d0
!           end if
!        end if
!     end do
!  end if

      if (jamasks == 1) then
!    store mask
         call store_cutcellmasks(numk, kc, numL, Lmask, xmL, ymL)
      end if

!  write(6,"('cutcelwu:', I4)") 9

      if (allocated(knp)) then
         deallocate (knp)
      end if
      if (allocated(ibm_link_cross_count)) then
         deallocate (ibm_link_cross_count, ibm_link_cross_x, ibm_link_cross_y)
      end if

      if (jamasks == 1) then
         if (allocated(Lmask)) then
            deallocate (Lmask)
         end if
         if (allocated(xmL)) then
            deallocate (xmL)
         end if
         if (allocated(ymL)) then
            deallocate (ymL)
         end if
      end if

      call READYY('CUTCELWU', -1.0_dp)

   contains

      subroutine ibm_snap_nodes_to_polygon(tolerance)
         real(kind=dp), intent(in) :: tolerance

         integer :: node, first, last, segment
         real(kind=dp) :: x1, y1, x2, y2, fraction, denominator, distance

         do node = 1, numk
            if (kc(node) == 1) then
               cycle
            end if
            first = 1
            do while (first <= NPL)
               do while (first <= NPL)
                  if (comparereal(xpl(first), dmiss) /= 0 .and. comparereal(ypl(first), dmiss) /= 0) then
                     exit
                  end if
                  first = first + 1
               end do
               if (first > NPL) then
                  exit
               end if

               last = first
               do while (last < NPL)
                  if (comparereal(xpl(last + 1), dmiss) == 0 .or. comparereal(ypl(last + 1), dmiss) == 0) then
                     exit
                  end if
                  last = last + 1
               end do

               if (last - first + 1 >= 2) then
                  do segment = first, last
                     x1 = xpl(segment)
                     y1 = ypl(segment)
                     if (segment == last) then
                        x2 = xpl(first)
                        y2 = ypl(first)
                     else
                        x2 = xpl(segment + 1)
                        y2 = ypl(segment + 1)
                     end if
                     denominator = (x2 - x1)**2 + (y2 - y1)**2
                     if (denominator <= tiny(1.0_dp)) then
                        fraction = 0.0_dp
                     else
                        fraction = max(0.0_dp, min(1.0_dp, &
                                                   ((xk(node) - x1) * (x2 - x1) + &
                                                    (yk(node) - y1) * (y2 - y1)) / denominator))
                     end if
                     distance = sqrt((xk(node) - (x1 + fraction * (x2 - x1)))**2 + &
                                     (yk(node) - (y1 + fraction * (y2 - y1)))**2)
                     if (distance <= tolerance) then
                        kc(node) = 1
                        exit
                     end if
                  end do
               end if
               if (kc(node) == 1) then
                  exit
               end if
               first = last + 1
            end do
         end do
      end subroutine ibm_snap_nodes_to_polygon

      subroutine ibm_find_crossed_links(crossing_count, crossing_x, crossing_y, tolerance, ierror_out)
         integer, dimension(:), intent(out) :: crossing_count !< Distinct polygon intersections per net link.
         real(kind=dp), dimension(:), intent(out) :: crossing_x !< First polygon intersection x coordinate per link.
         real(kind=dp), dimension(:), intent(out) :: crossing_y !< First polygon intersection y coordinate per link.
         real(kind=dp), intent(in) :: tolerance !< Coordinate tolerance for endpoint contacts and duplicate crossings.
         integer, intent(out) :: ierror_out !< Non-zero if the intersection search failed.

         integer, allocatable :: crossed_links(:), polygon_nodes(:)
         real(kind=dp), allocatable :: segment_weights(:), polygon_x(:), polygon_y(:)
         integer :: intersection_count, i, link, polygon_node, capacity, first, last, npolygon, endpoint_node
         real(kind=dp) :: intersection_x, intersection_y, endpoint_distance
         type(kdtree_instance) :: crossing_tree

         crossing_count = 0
         crossing_x = 0.0_dp
         crossing_y = 0.0_dp
         ierror_out = 0
         if (NPL < 2) then
            return
         end if

         capacity = max(1, numL)
         allocate (crossed_links(capacity), polygon_nodes(capacity), segment_weights(capacity))
         allocate (polygon_x(NPL + 1), polygon_y(NPL + 1))
         ierror_out = 0
         first = 1
         do while (first <= NPL)
            do while (first <= NPL)
               if (comparereal(xpl(first), dmiss) /= 0 .and. comparereal(ypl(first), dmiss) /= 0) then
                  exit
               end if
               first = first + 1
            end do
            if (first > NPL) then
               exit
            end if
            last = first
            do while (last < NPL)
               if (comparereal(xpl(last + 1), dmiss) == 0 .or. comparereal(ypl(last + 1), dmiss) == 0) then
                  exit
               end if
               last = last + 1
            end do

            npolygon = last - first + 1
            if (npolygon > 3) then
               if (dbdistance(xpl(first), ypl(first), xpl(last), ypl(last), jsferic, jasfer3D, dmiss) <= tolerance) then
                  npolygon = npolygon - 1
               end if
            end if
            if (npolygon >= 3) then
               polygon_x(1:npolygon) = xpl(first:first + npolygon - 1)
               polygon_y(1:npolygon) = ypl(first:first + npolygon - 1)
               polygon_x(npolygon + 1) = polygon_x(1)
               polygon_y(npolygon + 1) = polygon_y(1)
               call find_crossed_links_kdtree2(crossing_tree, npolygon + 1, polygon_x(1:npolygon + 1), &
                                               polygon_y(1:npolygon + 1), ITYPE_NETLINK, capacity, BOUNDARY_ALL, &
                                               intersection_count, crossed_links, polygon_nodes, segment_weights, ierror_out)
               if (ierror_out /= 0) then
                  return
               end if
               do i = 1, min(intersection_count, capacity)
                  link = crossed_links(i)
                  polygon_node = polygon_nodes(i)
                  if (link < 1 .or. link > size(crossing_count) .or. &
                      polygon_node < 1 .or. polygon_node > npolygon) then
                     cycle
                  end if
                  intersection_x = polygon_x(polygon_node) + segment_weights(i) * &
                                   (polygon_x(polygon_node + 1) - polygon_x(polygon_node))
                  intersection_y = polygon_y(polygon_node) + segment_weights(i) * &
                                   (polygon_y(polygon_node + 1) - polygon_y(polygon_node))
                  endpoint_distance = huge(1.0_dp)
                  do endpoint_node = 1, 2
                     if (kn(endpoint_node, link) < 1 .or. kn(endpoint_node, link) > numk) then
                        cycle
                     end if
                     endpoint_distance = min(endpoint_distance, &
                                             dbdistance(intersection_x, intersection_y, &
                                                        xk(kn(endpoint_node, link)), yk(kn(endpoint_node, link)), &
                                                        jsferic, jasfer3D, dmiss))
                  end do
                  if (endpoint_distance <= tolerance) then
                     cycle
                  end if
                  if (crossing_count(link) == 0) then
                     crossing_count(link) = 1
                     crossing_x(link) = intersection_x
                     crossing_y(link) = intersection_y
                  else if (dbdistance(intersection_x, intersection_y, crossing_x(link), crossing_y(link), &
                                      jsferic, jasfer3D, dmiss) > tolerance) then
                     crossing_count(link) = crossing_count(link) + 1
                  end if
               end do
            end if
            first = last + 1
         end do

         do link = 1, size(crossing_count)
            if (crossing_count(link) /= 1) then
               cycle
            end if
            if (kn(1, link) < 1 .or. kn(1, link) > numk .or. kn(2, link) < 1 .or. kn(2, link) > numk) then
               crossing_count(link) = 0
            else if (kc(kn(1, link)) == kc(kn(2, link))) then
               crossing_count(link) = 0
            end if
         end do
      end subroutine ibm_find_crossed_links

   end subroutine CUTCELwu

   !> Clip every Cartesian flow cell against the union of its Cutcelllist solids.
   subroutine cutcelwu_ibm_union(polygons)
      use m_immersed_boundary, only: ibm_state
      use messagehandling, only: LEVEL_ERROR, mess

      type(tpoly), dimension(:), allocatable, intent(in) :: polygons !< All solid components from Cutcelllist.
      type(t_ibm_clipped_mesh) :: clipped
      logical :: valid
      character(len=256) :: reason

      call ibm_clip_mesh(polygons, clipped, valid, reason)
      if (.not. valid) then
         call mess(LEVEL_ERROR, trim(reason))
         return
      end if
      call cutcelwu_discard_unmerged_topology()
      call cutcelwu_install_merged_mesh(clipped, polygons, during_initialization=.true.)
   end subroutine cutcelwu_ibm_union

   !> Install a validated clip and apply small-cell merging on top of the pristine topology.
   !!
   !! Every installation first restores the pristine topology saved by the previous one, so the merge set is selected
   !! again for the new geometry. The active-cell flags are then set to the cut-cell marker, as at initialization.
   subroutine cutcelwu_install_merged_mesh(clipped, polygons, during_initialization, topology_changed)
      use precision, only: dp
      use m_flowgeom, only: kfs, ln, lnx
      use m_flowparameters, only: immersed_boundary_merge_area_frac
      use m_immersed_boundary, only: ibm_state

      type(t_ibm_clipped_mesh), intent(in) :: clipped !< Validated clip on the pristine mesh.
      type(tpoly), dimension(:), intent(in) :: polygons !< All solid components used for the clip.
      logical, intent(in) :: during_initialization !< Passed to ibm_install_clipped_mesh.
      logical, intent(out), optional :: topology_changed !< Whether the installed link endpoints changed.
      integer, dimension(:), allocatable :: retained_target
      integer, dimension(:, :), allocatable :: old_ln
      real(kind=dp) :: snap_tol

      if (present(topology_changed)) then
         topology_changed = .false.
         old_ln = ln(:, 1:lnx)
      end if

      if (immersed_boundary_merge_area_frac <= 0.0_dp) then
         call ibm_install_clipped_mesh(clipped, during_initialization)
         if (present(topology_changed)) then
            topology_changed = any(old_ln /= ln(:, 1:lnx))
         end if
         return
      end if

      if (allocated(ibm_state%merge_target)) then
         retained_target = ibm_state%merge_target
      end if
      if (allocated(ibm_state%ln_unmerged)) then
         call cutcelwu_restore_unmerged_topology()
      end if
      call ibm_install_clipped_mesh(clipped, during_initialization)
      kfs(1:size(clipped%cut)) = merge(1, 0, clipped%cut)
      call cutcelwu_save_unmerged_topology()

      snap_tol = 1.0e-8_dp * min(ibm_state%grid%dx, ibm_state%grid%dy)
      call cutcelwu_merge_small_cells(polygons, snap_tol, retained_target)
      if (present(topology_changed)) then
         topology_changed = any(old_ln /= ln(:, 1:lnx))
      end if
   end subroutine cutcelwu_install_merged_mesh

   !> Store the pristine flow topology, cell areas and link widths before small-cell merging.
   subroutine cutcelwu_save_unmerged_topology()
      use m_flowgeom, only: ba, kfs, ln, nd, ndx, wu
      use m_immersed_boundary, only: ibm_state

      integer :: n

      call cutcelwu_discard_unmerged_topology()
      ibm_state%ln_unmerged = ln
      ibm_state%kfs_unmerged = kfs
      ibm_state%ba_unmerged = ba
      ibm_state%ba_wet_unmerged = ibm_state%ba_wet
      ibm_state%wu_unmerged = wu
      allocate (ibm_state%nd_lnx_unmerged(ndx), ibm_state%nd_ln_ptr(ndx + 1))
      ibm_state%nd_ln_ptr(1) = 1
      do n = 1, ndx
         ibm_state%nd_lnx_unmerged(n) = nd(n)%lnx
         ibm_state%nd_ln_ptr(n + 1) = ibm_state%nd_ln_ptr(n) + node_link_count(n)
      end do
      allocate (ibm_state%nd_ln_unmerged(ibm_state%nd_ln_ptr(ndx + 1) - 1))
      do n = 1, ndx
         if (node_link_count(n) > 0) then
            ibm_state%nd_ln_unmerged(ibm_state%nd_ln_ptr(n):ibm_state%nd_ln_ptr(n + 1) - 1) = nd(n)%ln
         end if
      end do
   contains
      integer function node_link_count(node)
         integer, intent(in) :: node

         node_link_count = 0
         if (allocated(nd(node)%ln)) then
            node_link_count = size(nd(node)%ln)
         end if
      end function node_link_count
   end subroutine cutcelwu_save_unmerged_topology

   !> Restore the pristine topology, cell areas and link widths saved before small-cell merging.
   subroutine cutcelwu_restore_unmerged_state()
      use m_flowgeom, only: ba, bai, wu
      use m_immersed_boundary, only: ibm_state

      call cutcelwu_restore_unmerged_topology()
      ba = ibm_state%ba_unmerged
      ibm_state%ba_wet = ibm_state%ba_wet_unmerged
      wu = ibm_state%wu_unmerged
      bai = 0.0_dp
      where (ba > 0.0_dp)
         bai = 1.0_dp / ba
      end where
   end subroutine cutcelwu_restore_unmerged_state

   !> Restore the flow topology and active-cell flags saved before small-cell merging.
   subroutine cutcelwu_restore_unmerged_topology()
      use m_flowgeom, only: kfs, ln, nd, ndx
      use m_immersed_boundary, only: ibm_state

      integer :: n

      ln = ibm_state%ln_unmerged
      kfs = ibm_state%kfs_unmerged
      do n = 1, ndx
         nd(n)%lnx = ibm_state%nd_lnx_unmerged(n)
         if (allocated(nd(n)%ln)) then
            deallocate (nd(n)%ln)
         end if
         allocate (nd(n)%ln(ibm_state%nd_ln_ptr(n + 1) - ibm_state%nd_ln_ptr(n)))
         if (size(nd(n)%ln) > 0) then
            nd(n)%ln = ibm_state%nd_ln_unmerged(ibm_state%nd_ln_ptr(n):ibm_state%nd_ln_ptr(n + 1) - 1)
         end if
      end do
   end subroutine cutcelwu_restore_unmerged_topology

   !> Forget a saved pre-merge topology, so that the next installation saves a fresh one.
   subroutine cutcelwu_discard_unmerged_topology()
      use m_immersed_boundary, only: ibm_state

      if (allocated(ibm_state%ln_unmerged)) then
         deallocate (ibm_state%ln_unmerged)
      end if
      if (allocated(ibm_state%kfs_unmerged)) then
         deallocate (ibm_state%kfs_unmerged)
      end if
      if (allocated(ibm_state%nd_lnx_unmerged)) then
         deallocate (ibm_state%nd_lnx_unmerged)
      end if
      if (allocated(ibm_state%nd_ln_ptr)) then
         deallocate (ibm_state%nd_ln_ptr)
      end if
      if (allocated(ibm_state%nd_ln_unmerged)) then
         deallocate (ibm_state%nd_ln_unmerged)
      end if
      if (allocated(ibm_state%ba_unmerged)) then
         deallocate (ibm_state%ba_unmerged)
      end if
      if (allocated(ibm_state%ba_wet_unmerged)) then
         deallocate (ibm_state%ba_wet_unmerged)
      end if
      if (allocated(ibm_state%wu_unmerged)) then
         deallocate (ibm_state%wu_unmerged)
      end if
      if (allocated(ibm_state%merge_target)) then
         deallocate (ibm_state%merge_target)
      end if
   end subroutine cutcelwu_discard_unmerged_topology

   !> Reclip the pristine mesh without modifying the current flow geometry.
   subroutine ibm_clip_mesh(polygons, clipped, valid, reason)
      use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
      use m_flow, only: baorgfracmin
      use m_flowgeom, only: bamin, lne2ln, lnx
      use m_netw, only: netcell, nump, xk, yk
      use m_tpoly, only: isize_tpoly
      use m_immersed_boundary, only: ibm_polygon_area, ibm_state

      type(tpoly), dimension(:), allocatable, intent(in) :: polygons !< All solid components from Cutcelllist.
      type(t_ibm_clipped_mesh), intent(out) :: clipped !< Candidate geometry, usable only when valid.
      logical, intent(out) :: valid !< Whether all cells were clipped.
      character(len=*), intent(out) :: reason !< Failure explanation, empty on success.

      real(kind=dp), allocatable :: wet_x(:), wet_y(:), next_x(:), next_y(:)
      real(kind=dp) :: cell_x(4), cell_y(4), full_area, wet_area, area_tol, snap_tol
      real(kind=dp) :: side_dx, side_dy, side_length
      real(kind=dp) :: edge_dx, edge_dy, edge_length, projection_1, projection_2
      real(kind=dp) :: cross_1, cross_2, face_width, x1, y1, x2, y2
      integer :: n, p, n_polygons, n_wet, n_next, n_area_vertices, ll, ll_next, i, j, l, lf, ierror
      logical :: polygon_bounds_overlap

      valid = .false.
      reason = ''
      if (.not. allocated(polygons)) then
         reason = 'ImmersedBoundary=1: union clipping requires Cutcelllist polygons.'
         return
      end if
      if (.not. allocated(ibm_state%ba_full)) then
         reason = 'ImmersedBoundary=1: union clipping requires full-cell areas.'
         return
      end if
      if (.not. allocated(ibm_state%wu_full)) then
         reason = 'ImmersedBoundary=1: union clipping requires full-link widths.'
         return
      end if
      if (.not. ieee_is_finite(ibm_state%grid%dx) .or. .not. ieee_is_finite(ibm_state%grid%dy) .or. &
          ibm_state%grid%dx <= 0.0_dp .or. ibm_state%grid%dy <= 0.0_dp) then
         reason = 'ImmersedBoundary=1: union clipping requires positive Cartesian grid spacing.'
         return
      end if

      n_polygons = isize_tpoly(polygons)
      if (n_polygons < 1 .or. size(ibm_state%ba_full) < nump .or. size(ibm_state%wu_full) < lnx) then
         reason = 'ImmersedBoundary=1: union clipping has no polygons or incomplete full-cell metrics.'
         return
      end if

      snap_tol = 1.0e-8_dp * min(ibm_state%grid%dx, ibm_state%grid%dy)
      allocate (clipped%wet_polygon(nump), clipped%area(nump), clipped%wet_area(nump), clipped%cut(nump))
      clipped%width = ibm_state%wu_full(1:lnx)
      clipped%area = 0.0_dp
      clipped%wet_area = 0.0_dp
      clipped%cut = .false.

      do n = 1, nump
         if (netcell(n)%n /= 4) then
            write (reason, '(a,i0)') 'ImmersedBoundary=1: union clipping requires four corners for flow cell ', n
            return
         end if
         do ll = 1, 4
            l = netcell(n)%nod(ll)
            cell_x(ll) = xk(l)
            cell_y(ll) = yk(l)
         end do
         full_area = ibm_state%ba_full(n)
         if (full_area <= 0.0_dp .or. .not. ieee_is_finite(full_area)) then
            write (reason, '(a,i0)') 'ImmersedBoundary=1: invalid full-cell area for flow cell ', n
            return
         end if
         if (any(abs(netcell(n)%lin(1:4)) < 1) .or. any(abs(netcell(n)%lin(1:4)) > size(lne2ln))) then
            write (reason, '(a,i0)') 'ImmersedBoundary=1: invalid net links for flow cell ', n
            return
         end if
         if (any(lne2ln(abs(netcell(n)%lin(1:4))) > lnx)) then
            write (reason, '(a,i0)') 'ImmersedBoundary=1: invalid mapping to flow links for cell ', n
            return
         end if

         allocate (wet_x(4), wet_y(4))
         wet_x = cell_x
         wet_y = cell_y
         n_wet = 4
         do p = 1, n_polygons
            if (.not. allocated(polygons(p)%x) .or. .not. allocated(polygons(p)%y)) then
               reason = 'ImmersedBoundary=1: invalid solid polygon in Cutcelllist.'
               return
            end if
            if (polygons(p)%len < 3 .or. polygons(p)%len > size(polygons(p)%x) .or. &
                polygons(p)%len > size(polygons(p)%y)) then
               reason = 'ImmersedBoundary=1: invalid solid polygon in Cutcelllist.'
               return
            end if
            if (n_wet == 0) then
               exit
            end if

            polygon_bounds_overlap = polygons(p)%xmax >= minval(cell_x) - snap_tol .and. &
                                     polygons(p)%xmin <= maxval(cell_x) + snap_tol .and. &
                                     polygons(p)%ymax >= minval(cell_y) - snap_tol .and. &
                                     polygons(p)%ymin <= maxval(cell_y) + snap_tol
            if (.not. polygon_bounds_overlap) then
               cycle
            end if

            call ibm_subtract_solid_polygon(polygons(p), wet_x, wet_y, n_wet, snap_tol, next_x, next_y, &
                                            n_next, ierror)
            if (ierror /= 0) then
               if (ierror == ibm_union_disconnected) then
                  write (reason, '(a,i0)') &
                     'ImmersedBoundary=1: union clipping creates disconnected wet geometry in flow cell ', n
               else
                  write (reason, '(a,i0,a,i0,a,i0,a)') &
                     'ImmersedBoundary=1: polygon subtraction failed in flow cell ', n, &
                     ' for Cutcelllist polygon ', p, ' (Polypack error ', ierror, ')'
               end if
               return
            end if
            call move_alloc(next_x, wet_x)
            call move_alloc(next_y, wet_y)
            n_wet = n_next
         end do

         n_area_vertices = n_wet
         if (n_area_vertices > 3) then
            if (sqrt((wet_x(n_area_vertices) - wet_x(1))**2 + (wet_y(n_area_vertices) - wet_y(1))**2) <= snap_tol) then
               n_area_vertices = n_area_vertices - 1
            end if
         end if
         call ibm_polygon_area(wet_x(1:n_area_vertices), wet_y(1:n_area_vertices), wet_area)
         wet_area = abs(wet_area)
         area_tol = 1.0e-10_dp * full_area
         if (.not. ieee_is_finite(wet_area) .or. wet_area < -area_tol .or. wet_area > full_area + area_tol) then
            write (reason, '(a,i0)') 'ImmersedBoundary=1: union-clipped area is invalid in flow cell ', n
            return
         end if
         wet_area = max(0.0_dp, min(full_area, wet_area))
         if (wet_area <= area_tol) then
            do ll = 1, 4
               l = abs(netcell(n)%lin(ll))
               lf = lne2ln(l)
               if (lf > 0) then
                  clipped%width(lf) = 0.0_dp
               end if
            end do
            allocate (clipped%wet_polygon(n)%x(0), clipped%wet_polygon(n)%y(0))
            deallocate (wet_x, wet_y)
            cycle
         end if
         if (wet_area >= full_area - area_tol) then
            clipped%wet_area(n) = full_area
            clipped%area(n) = full_area
            clipped%wet_polygon(n)%x = cell_x
            clipped%wet_polygon(n)%y = cell_y
            deallocate (wet_x, wet_y)
            cycle
         end if

         clipped%cut(n) = .true.
         clipped%wet_area(n) = wet_area
         clipped%area(n) = max(wet_area, baorgfracmin * full_area, bamin)
         call move_alloc(wet_x, clipped%wet_polygon(n)%x)
         call move_alloc(wet_y, clipped%wet_polygon(n)%y)

         do ll = 1, 4
            ll_next = ll + 1
            if (ll_next > 4) then
               ll_next = 1
            end if
            side_dx = cell_x(ll_next) - cell_x(ll)
            side_dy = cell_y(ll_next) - cell_y(ll)
            side_length = sqrt(side_dx * side_dx + side_dy * side_dy)
            if (side_length <= tiny(1.0_dp)) then
               write (reason, '(a,i0)') 'ImmersedBoundary=1: zero-length cell face in flow cell ', n
               return
            end if
            face_width = 0.0_dp
            do i = 1, n_wet
               j = i + 1
               if (j > n_wet) then
                  j = 1
               end if
               x1 = clipped%wet_polygon(n)%x(i)
               y1 = clipped%wet_polygon(n)%y(i)
               x2 = clipped%wet_polygon(n)%x(j)
               y2 = clipped%wet_polygon(n)%y(j)
               edge_dx = x2 - x1
               edge_dy = y2 - y1
               edge_length = sqrt(edge_dx * edge_dx + edge_dy * edge_dy)
               cross_1 = abs((x1 - cell_x(ll)) * side_dy - (y1 - cell_y(ll)) * side_dx)
               cross_2 = abs((x2 - cell_x(ll)) * side_dy - (y2 - cell_y(ll)) * side_dx)
               projection_1 = ((x1 - cell_x(ll)) * side_dx + (y1 - cell_y(ll)) * side_dy) / side_length
               projection_2 = ((x2 - cell_x(ll)) * side_dx + (y2 - cell_y(ll)) * side_dy) / side_length
               if (cross_1 <= snap_tol * side_length .and. cross_2 <= snap_tol * side_length .and. &
                   min(projection_1, projection_2) >= -snap_tol .and. &
                   max(projection_1, projection_2) <= side_length + snap_tol) then
                  face_width = face_width + edge_length
               end if
            end do
            l = abs(netcell(n)%lin(ll))
            lf = lne2ln(l)
            if (lf > 0) then
               ! Intersect apertures from both adjacent cells so a later wet cell cannot reopen a solid face.
               clipped%width(lf) = min(clipped%width(lf), max(0.0_dp, face_width))
            end if
         end do

      end do
      valid = .true.
   end subroutine ibm_clip_mesh

   !> Install a validated clip without changing flow-cell or link indices.
   subroutine ibm_install_clipped_mesh(clipped, during_initialization)
      use m_flowgeom, only: ba, bai, kfs, lnx, nd, wu
      use m_immersed_boundary, only: ibm_state

      type(t_ibm_clipped_mesh), intent(in) :: clipped !< Validated clip on the current mesh.
      logical, intent(in) :: during_initialization !< Preserve initialization's uncut polygons and cut-cell flags.
      integer :: n, ncell

      ncell = size(clipped%area)
      wu(1:lnx) = clipped%width
      if (allocated(ibm_state%ba_wet)) then
         ibm_state%ba_wet(1:ncell) = clipped%wet_area
      end if
      do n = 1, ncell
         if (during_initialization) then
            kfs(n) = merge(1, 0, clipped%cut(n))
            if (.not. clipped%cut(n) .and. clipped%area(n) > 0.0_dp) then
               cycle
            end if
         end if
         ba(n) = clipped%area(n)
         nd(n)%x = clipped%wet_polygon(n)%x
         nd(n)%y = clipped%wet_polygon(n)%y
         if (ba(n) <= 0.0_dp) then
            bai(n) = 0.0_dp
         else if (.not. during_initialization) then
            bai(n) = 1.0_dp / ba(n)
         end if
      end do
   end subroutine ibm_install_clipped_mesh

   !> Assemble IBM metrics from the installed or a candidate fixed-grid clip.
   subroutine ibm_build_mesh_metrics(state, valid, error_index, reason, clipped)
      use m_flow, only: baorgfracmin
      use m_flowgeom, only: ba, bamin, ln, lncn, lnx, nd, ndx2d, wu
      use m_flowparameters, only: immersed_boundary_cartesian_tol, immersed_boundary_small_edge_frac
      use m_immersed_boundary, only: ibm_build_geometry, t_ibm_state
      use m_netw, only: netcell, xk, yk

      type(t_ibm_state), intent(inout) :: state !< IBM metadata replaced by the geometry build.
      logical, intent(out) :: valid !< Whether the metrics were built successfully.
      integer, intent(out) :: error_index !< Offending cell/link index, if known.
      character(len=*), intent(out) :: reason !< Failure explanation, empty on success.
      type(t_ibm_clipped_mesh), optional, intent(in) :: clipped !< Candidate geometry in place of the installed one.

      real(kind=dp), allocatable, dimension(:, :) :: corner_x, corner_y, wet_x, wet_y, face_x, face_y
      integer, allocatable, dimension(:) :: wet_count
      integer :: n, L, max_vertices

      valid = .false.
      error_index = 0
      reason = ''
      if (.not. allocated(state%ba_full) .or. .not. allocated(state%wu_full)) then
         reason = 'full-cell or full-link metrics were not saved'
         return
      end if
      allocate (corner_x(4, ndx2d), corner_y(4, ndx2d), wet_count(ndx2d))
      allocate (face_x(2, lnx), face_y(2, lnx))
      max_vertices = 8
      do n = 1, ndx2d
         error_index = n
         if (netcell(n)%n /= 4) then
            reason = 'flow cell no longer has four Cartesian corners'
            return
         end if
         corner_x(:, n) = xk(netcell(n)%nod(1:4))
         corner_y(:, n) = yk(netcell(n)%nod(1:4))
         if (present(clipped)) then
            wet_count(n) = size(clipped%wet_polygon(n)%x)
         else
            if (.not. allocated(nd(n)%x) .or. .not. allocated(nd(n)%y)) then
               reason = 'flow cell has no clipped polygon coordinates'
               return
            end if
            if (size(nd(n)%x) /= size(nd(n)%y)) then
               reason = 'flow-cell polygon coordinate arrays have different lengths'
               return
            end if
            wet_count(n) = size(nd(n)%x)
         end if
         max_vertices = max(max_vertices, wet_count(n))
      end do
      allocate (wet_x(max_vertices, ndx2d), wet_y(max_vertices, ndx2d))
      wet_x = 0.0_dp
      wet_y = 0.0_dp
      do n = 1, ndx2d
         if (present(clipped)) then
            wet_x(1:wet_count(n), n) = clipped%wet_polygon(n)%x
            wet_y(1:wet_count(n), n) = clipped%wet_polygon(n)%y
         else
            wet_x(1:wet_count(n), n) = nd(n)%x
            wet_y(1:wet_count(n), n) = nd(n)%y
         end if
      end do
      do L = 1, lnx
         face_x(:, L) = xk(lncn(:, L))
         face_y(:, L) = yk(lncn(:, L))
      end do
      if (present(clipped)) then
         call ibm_build_geometry(corner_x, corner_y, wet_x, wet_y, wet_count, state%ba_full, clipped%area, &
                                 ln(:, 1:lnx), face_x, face_y, state%wu_full, clipped%width, state%grid%dx, state%grid%dy, &
                                 baorgfracmin, bamin, immersed_boundary_cartesian_tol, immersed_boundary_small_edge_frac, &
                                 state, valid, error_index, reason)
      else
         call ibm_build_geometry(corner_x, corner_y, wet_x, wet_y, wet_count, state%ba_full, ba, &
                                 ln(:, 1:lnx), face_x, face_y, state%wu_full, wu, state%grid%dx, state%grid%dy, &
                                 baorgfracmin, bamin, immersed_boundary_cartesian_tol, immersed_boundary_small_edge_frac, &
                                 state, valid, error_index, reason)
      end if
   end subroutine ibm_build_mesh_metrics

   !> Subtract one solid from a wet polygon using Polypack's difference operation.
   subroutine ibm_subtract_solid_polygon(solid, subject_x, subject_y, subject_count, perturbation_tol, wet_x, wet_y, &
                                         wet_count, error_code)
      use precision, only: dp
      use m_polygon, only: npl, savepol, restorepol
      use m_tpoly, only: tpoly, pol_to_tpoly, dealloc_tpoly
      use m_addtopol, only: addtopol

      type(tpoly), intent(in) :: solid !< Solid polygon to remove from the wet subject.
      real(kind=dp), dimension(:), intent(in) :: subject_x !< Current wet-polygon x coordinates.
      real(kind=dp), dimension(:), intent(in) :: subject_y !< Current wet-polygon y coordinates.
      integer, intent(in) :: subject_count !< Number of current wet-polygon vertices.
      real(kind=dp), intent(in) :: perturbation_tol !< Scale for retrying coincident-edge clipping.
      real(kind=dp), dimension(:), allocatable, intent(out) :: wet_x !< Resulting wet-polygon x coordinates.
      real(kind=dp), dimension(:), allocatable, intent(out) :: wet_y !< Resulting wet-polygon y coordinates.
      integer, intent(out) :: wet_count !< Result vertex count, or -1 for disconnected geometry.
      integer, intent(out) :: error_code !< Non-zero if Polypack fails or the result is disconnected.

      integer, parameter :: max_workspace = 1000000
      integer :: workspace_size, ierr, component_count, polygon_length, perturb_attempt
      integer, allocatable :: iwrk(:)
      real(kind=dp), allocatable :: rwrk(:), shifted_x(:), shifted_y(:)
      real(kind=dp) :: subject_offset_x, subject_offset_y
      real(kind=dp), parameter :: offset_x_factor(9) = &
                                  [0.0_dp, 1.0_dp, 0.0_dp, -1.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, -1.0_dp, -1.0_dp]
      real(kind=dp), parameter :: offset_y_factor(9) = &
                                  [0.0_dp, 0.0_dp, 1.0_dp, 0.0_dp, -1.0_dp, 1.0_dp, -1.0_dp, 1.0_dp, -1.0_dp]
      type(tpoly), dimension(:), allocatable :: components

      wet_count = -1
      error_code = 1
      if (.not. allocated(solid%x) .or. .not. allocated(solid%y)) then
         return
      end if
      if (solid%len < 3 .or. solid%len > size(solid%x) .or. solid%len > size(solid%y) .or. &
          subject_count < 3 .or. size(subject_x) < subject_count .or. size(subject_y) < subject_count) then
         return
      end if

      workspace_size = min(max_workspace, max(128, 16 * (solid%len + subject_count)))
      allocate (rwrk(workspace_size), iwrk(workspace_size))
      allocate (shifted_x(subject_count), shifted_y(subject_count))
      call savepol()
      ! Polypack can fail on exactly shared edges; translate only the subject for clipping and undo that translation in the result.
      do perturb_attempt = 1, size(offset_x_factor)
         subject_offset_x = offset_x_factor(perturb_attempt) * perturbation_tol
         subject_offset_y = offset_y_factor(perturb_attempt) * perturbation_tol
         shifted_x = subject_x(1:subject_count) + subject_offset_x
         shifted_y = subject_y(1:subject_count) + subject_offset_y
         do
            npl = 0
            call PPDIPO(solid%x, solid%y, solid%len, shifted_x, shifted_y, subject_count, rwrk, iwrk, &
                        workspace_size, addtopol, ierr)
            if (ierr == 0 .or. ierr > 3 .or. workspace_size >= max_workspace) then
               exit
            end if
            deallocate (rwrk, iwrk)
            workspace_size = min(max_workspace, 2 * workspace_size)
            allocate (rwrk(workspace_size), iwrk(workspace_size))
         end do
         if (ierr == 0 .or. ierr <= 3) then
            exit
         end if
      end do

      if (ierr == 0) then
         if (npl > 0) then
            allocate (components(1))
            call pol_to_tpoly(component_count, components, keepExisting=.false.)
         else
            component_count = 0
         end if
         if (component_count == 0) then
            allocate (wet_x(0), wet_y(0))
            wet_count = 0
            error_code = 0
         else if (component_count == 1) then
            polygon_length = components(1)%len
            allocate (wet_x(polygon_length), wet_y(polygon_length))
            wet_x = components(1)%x(1:polygon_length) - subject_offset_x
            wet_y = components(1)%y(1:polygon_length) - subject_offset_y
            wet_count = polygon_length
            error_code = 0
         else
            error_code = ibm_union_disconnected
         end if
      end if

      call restorepol()
      if (allocated(components)) then
         call dealloc_tpoly(components)
      end if
      deallocate (rwrk, iwrk, shifted_x, shifted_y)
   end subroutine ibm_subtract_solid_polygon

   !> Merge each selected small wet cell into its target: rewire its remaining links to the target and make it solid.
   !!
   !! The shared link between the two cells is kept in the link list with zero width.
   !! The removed wet area is not added to the target, because the target polygon is not updated.
   subroutine cutcelwu_apply_small_cell_merges(merge_target, merge_link, owned)
      use m_flowgeom, only: nd, ln, wu, kfs, ba, bai
      use m_immersed_boundary, only: ibm_state

      integer, dimension(:), intent(in) :: merge_target !< Target cell per source cell, zero otherwise.
      integer, dimension(:), intent(in) :: merge_link !< Shared link per source cell, zero otherwise.
      logical, dimension(:), intent(in) :: owned !< Cells owned by this rank, counted in nmerged.

      integer, dimension(:), allocatable :: moved
      integer :: icell, itgt, l0, i, lk, v, k

      ibm_state%nmerged = 0
      do icell = 1, size(merge_target)
         itgt = merge_target(icell)
         if (itgt <= 0) then
            cycle
         end if
         l0 = merge_link(icell)

         allocate (moved(nd(icell)%lnx))
         k = 0
         do i = 1, nd(icell)%lnx
            v = nd(icell)%ln(i)
            lk = abs(v)
            if (lk == l0) then
               cycle
            end if
            if (ln(1, lk) == icell) then
               ln(1, lk) = itgt
            else
               ln(2, lk) = itgt
            end if
            k = k + 1
            moved(k) = sign(lk, v)
         end do
         call ibm_node_replace_links(nd(itgt), l0, moved(1:k))
         deallocate (moved)

         wu(l0) = 0.0_dp
         ba(icell) = 0.0_dp
         bai(icell) = 0.0_dp
         kfs(icell) = 0
         nd(icell)%lnx = 0
         if (allocated(nd(icell)%ln)) then
            deallocate (nd(icell)%ln)
         end if
         allocate (nd(icell)%ln(0))
         if (allocated(nd(icell)%x)) then
            deallocate (nd(icell)%x)
         end if
         if (allocated(nd(icell)%y)) then
            deallocate (nd(icell)%y)
         end if
         allocate (nd(icell)%x(0), nd(icell)%y(0))
         if (owned(icell)) then
            ibm_state%nmerged = ibm_state%nmerged + 1
         end if
      end do
   end subroutine cutcelwu_apply_small_cell_merges

   !> Share the owned small-cell merge decisions with the ghost cells of every rank.
   !!
   !! Each owned source sends the global id of its target through the ghost exchange. A ghost copy of a source
   !! applies the owner's decision and finds the shared link in its own link list. ok is cleared when a ghost copy
   !! within ibm_merge_max_ghost_level cannot apply it. Deeper copies stay unmerged, since they are outside the stencil.
   subroutine cutcelwu_share_small_cell_merges(merge_target, merge_link, owned, ok)
      use m_flowgeom, only: ndx
      use m_netw, only: nump
      use m_partitioninfo, only: my_rank, idomain, iglobal_s, ighostlev_cellbased, ITYPE_Sall, update_ghosts

      integer, dimension(:), intent(inout) :: merge_target !< Target cell per source cell, zero otherwise.
      integer, dimension(:), intent(inout) :: merge_link !< Shared link per source cell, zero otherwise.
      logical, dimension(:), intent(out) :: owned !< Whether this rank owns the cell.
      integer, intent(inout) :: ok !< Set to zero when a decision cannot be applied on this rank.

      real(kind=dp), allocatable :: gid_send(:)
      integer, allocatable :: loc_of_gid(:)
      integer :: n, t, lk, g, ierror

      owned = .false.
      do n = 1, nump
         owned(n) = idomain(n) == my_rank
      end do
      merge_target(nump + 1:) = 0
      merge_link(nump + 1:) = 0

      allocate (gid_send(ndx))
      gid_send = 0.0_dp
      do n = 1, nump
         if (owned(n) .and. merge_target(n) > 0) then
            gid_send(n) = real(iglobal_s(merge_target(n)), kind=dp)
         end if
      end do
      call update_ghosts(ITYPE_Sall, 1, ndx, gid_send, ierror)

      allocate (loc_of_gid(max(0, maxval(iglobal_s(1:nump)))))
      loc_of_gid = 0
      do n = 1, nump
         if (iglobal_s(n) > 0) then
            loc_of_gid(iglobal_s(n)) = n
         end if
      end do

      do n = 1, nump
         if (owned(n)) cycle
         merge_target(n) = 0
         merge_link(n) = 0
         g = nint(gid_send(n))
         if (g <= 0) cycle
         t = 0
         if (g <= size(loc_of_gid)) then
            t = loc_of_gid(g)
         end if
         lk = 0
         if (t > 0) then
            lk = ibm_link_between(n, t)
         end if
         if (lk > 0) then
            merge_target(n) = t
            merge_link(n) = lk
         else if (ighostlev_cellbased(n) <= ibm_merge_max_ghost_level) then
            ok = 0
         end if
      end do
      deallocate (gid_send, loc_of_gid)
   end subroutine cutcelwu_share_small_cell_merges

   !> Return the flow link between two cells, or zero when they are not connected.
   integer function ibm_link_between(icell, jcell)
      use m_flowgeom, only: nd, ln

      integer, intent(in) :: icell !< First flow cell.
      integer, intent(in) :: jcell !< Second flow cell.

      integer :: i, lk

      ibm_link_between = 0
      do i = 1, nd(icell)%lnx
         lk = abs(nd(icell)%ln(i))
         if (ln(1, lk) == jcell .or. ln(2, lk) == jcell) then
            ibm_link_between = lk
            return
         end if
      end do
   end function ibm_link_between

   !> Select small-cell merges for the current IBM cut-cell state and apply them. Opt-in via ImmersedBoundaryMergeAreaFrac.
   !!
   !! Each target wet polygon becomes the wet region of its own cell plus all cells merged into it, so the
   !! rewired links lie on the boundary of their target. The region is the bounding box of the group, minus the
   !! other cells inside that box, minus the solids.
   subroutine cutcelwu_merge_small_cells(polygons, snap_tol, retained_target)
      use precision, only: dp
      use m_flowgeom
      use m_netw
      use m_flow, only: baorgfracmin
      use m_flowparameters, only: immersed_boundary_merge_area_frac
      use m_partitioninfo, only: jampi, reduce_int_min
      use m_tpoly, only: tpoly
      use m_immersed_boundary, only: ibm_state, ibm_select_small_cell_merges
      use messagehandling, only: LEVEL_ERROR, mess

      type(tpoly), dimension(:), intent(in) :: polygons !< All solid components from Cutcelllist.
      real(kind=dp), intent(in) :: snap_tol !< Snapping tolerance for polygon clipping.
      integer, dimension(:), allocatable, intent(in) :: retained_target !< Previous merge map for storage-floor hysteresis.

      integer, allocatable :: merge_target(:), merge_link(:)
      logical, allocatable :: done(:), owned(:), is_target(:)
      real(kind=dp), allocatable :: wet_x(:), wet_y(:)
      real(kind=dp) :: area
      integer :: s, t, ierror, ok

      allocate (merge_target(size(kfs)), merge_link(size(kfs)), done(size(kfs)), owned(size(kfs)), is_target(size(kfs)))
      if (allocated(retained_target)) then
         call ibm_select_small_cell_merges(kcu, ln, wu, kfs, ibm_state%ba_wet, ibm_state%ba_full, &
                                           immersed_boundary_merge_area_frac, merge_target, merge_link, &
                                           retained_target, baorgfracmin, bamin)
      else
         call ibm_select_small_cell_merges(kcu, ln, wu, kfs, ibm_state%ba_wet, ibm_state%ba_full, &
                                           immersed_boundary_merge_area_frac, merge_target, merge_link)
      end if
      is_target = .false.
      ok = 1
      ! Until the merge is applied, the live mesh is unmerged, so a failed merge must not leave a stale target map.
      if (allocated(ibm_state%merge_target)) then
         deallocate (ibm_state%merge_target)
      end if
      allocate (ibm_state%merge_target(size(merge_target)))
      ibm_state%merge_target = 0

      if (jampi > 0) then
         call cutcelwu_share_small_cell_merges(merge_target, merge_link, owned, ok)
      else
         owned = .false.
         owned(1:nump) = .true.
      end if

      ! Validate every owned target before changing any geometry, so that all ranks agree on the outcome.
      done = .false.
      do s = 1, size(merge_target)
         if (ok == 0) then
            exit
         end if
         t = merge_target(s)
         if (t <= 0) then
            cycle
         end if
         if (done(t)) then
            cycle
         end if
         done(t) = .true.
         if (.not. owned(t)) then
            cycle
         end if
         call ibm_merged_wet_polygon(t, merge_target, polygons, snap_tol, wet_x, wet_y, area, ierror)
         if (ierror /= 0) then
            ok = 0
         else
            deallocate (wet_x, wet_y)
         end if
      end do

      if (jampi > 0) then
         call reduce_int_min(ok)
      end if
      if (ok == 0) then
         call mess(LEVEL_ERROR, 'ImmersedBoundaryMergeAreaFrac: merge stencil or merge target is not available on a rank.')
      end if

      if (ok == 1) then
         done = .false.
         do s = 1, size(merge_target)
            t = merge_target(s)
            if (t <= 0) then
               cycle
            end if
            if (done(t)) then
               cycle
            end if
            done(t) = .true.
            if (.not. owned(t)) then
               cycle
            end if
            call ibm_merged_wet_polygon(t, merge_target, polygons, snap_tol, wet_x, wet_y, area, ierror)

            ibm_state%ba_wet(t) = area
            ba(t) = max(area, baorgfracmin * ibm_state%ba_full(t))
            ba(t) = max(ba(t), bamin)
            if (allocated(nd(t)%x)) then
               deallocate (nd(t)%x)
            end if
            if (allocated(nd(t)%y)) then
               deallocate (nd(t)%y)
            end if
            allocate (nd(t)%x(size(wet_x)), nd(t)%y(size(wet_y)))
            nd(t)%x = wet_x
            nd(t)%y = wet_y
            is_target(t) = .true.
            deallocate (wet_x, wet_y)
         end do

         call cutcelwu_apply_small_cell_merges(merge_target, merge_link, owned)
         if (jampi > 0) then
            call ibm_share_merged_targets(is_target, ba)
            call ibm_share_merged_targets(is_target, ibm_state%ba_wet)
            call ibm_share_merged_polygons(is_target)
         end if
         do s = 1, size(merge_target)
            t = merge_target(s)
            if (t <= 0) then
               cycle
            end if
            if (ba(t) > 0.0_dp) then
               bai(t) = 1.0_dp / ba(t)
            else
               bai(t) = 0.0_dp
            end if
         end do
         ibm_state%merge_target = merge_target
      end if
      deallocate (merge_target, merge_link, done, owned, is_target)
   end subroutine cutcelwu_merge_small_cells

   !> Wet polygon of a merge target: its own wet region plus the cells merged into it, clipped by the solids.
   !!
   !! The region is the bounding box of the group, minus the other flow cells whose centroid lies in that box, minus
   !! the solids. On error the wet polygon is not allocated and error_code is non-zero.
   subroutine ibm_merged_wet_polygon(t, merge_target, polygons, snap_tol, wet_x, wet_y, wet_area, error_code)
      use precision, only: dp
      use m_netw, only: nump, netcell, xk, yk
      use m_partitioninfo, only: jampi, ighostlev_cellbased
      use m_tpoly, only: tpoly
      use messagehandling, only: LEVEL_ERROR, mess

      integer, intent(in) :: t !< Target flow cell.
      integer, dimension(:), intent(in) :: merge_target !< Target cell per source cell, zero otherwise.
      type(tpoly), dimension(:), intent(in) :: polygons !< All solid components from Cutcelllist.
      real(kind=dp), intent(in) :: snap_tol !< Snapping tolerance for polygon clipping.
      real(kind=dp), dimension(:), allocatable, intent(out) :: wet_x !< Wet-polygon x coordinates.
      real(kind=dp), dimension(:), allocatable, intent(out) :: wet_y !< Wet-polygon y coordinates.
      real(kind=dp), intent(out) :: wet_area !< Wet area of the merged region.
      integer, intent(out) :: error_code !< Non-zero if the region cannot be used.

      logical, allocatable :: in_group(:)
      real(kind=dp), allocatable :: region_x(:), region_y(:), next_x(:), next_y(:)
      real(kind=dp) :: xmin, xmax, ymin, ymax, cx, cy, cell_x(4), cell_y(4)
      integer :: m, k, k2, ll, l, n_region, n_wet, n_next, ierror
      type(tpoly) :: cell_solid

      error_code = 0
      wet_area = 0.0_dp
      allocate (in_group(size(merge_target)))
      in_group = merge_target == t
      in_group(t) = .true.

      xmin = huge(1.0_dp)
      ymin = huge(1.0_dp)
      xmax = -huge(1.0_dp)
      ymax = -huge(1.0_dp)
      do m = 1, nump
         if (.not. in_group(m)) then
            cycle
         end if
         do ll = 1, 4
            l = netcell(m)%nod(ll)
            xmin = min(xmin, xk(l))
            xmax = max(xmax, xk(l))
            ymin = min(ymin, yk(l))
            ymax = max(ymax, yk(l))
         end do
      end do

      allocate (region_x(4), region_y(4))
      region_x = [xmin, xmax, xmax, xmin]
      region_y = [ymin, ymin, ymax, ymax]
      n_region = 4

      do m = 1, nump
         if (error_code /= 0) then
            exit
         end if
         if (in_group(m)) then
            cycle
         end if
         do ll = 1, 4
            l = netcell(m)%nod(ll)
            cell_x(ll) = xk(l)
            cell_y(ll) = yk(l)
         end do
         cx = sum(cell_x) / 4.0_dp
         cy = sum(cell_y) / 4.0_dp
         if (cx <= xmin .or. cx >= xmax .or. cy <= ymin .or. cy >= ymax) then
            cycle
         end if
         if (jampi > 0) then
            if (ighostlev_cellbased(m) > ibm_merge_max_ghost_level) then
               call mess(LEVEL_ERROR, 'ImmersedBoundaryMergeAreaFrac: flow cell in the merged region is beyond the ghost stencil, cell ', t)
               error_code = 2
               cycle
            end if
         end if
         cell_solid%len = 4
         cell_solid%x = cell_x
         cell_solid%y = cell_y
         cell_solid%xmin = minval(cell_x)
         cell_solid%xmax = maxval(cell_x)
         cell_solid%ymin = minval(cell_y)
         cell_solid%ymax = maxval(cell_y)
         call ibm_subtract_solid_polygon(cell_solid, region_x, region_y, n_region, snap_tol, next_x, next_y, &
                                         n_next, ierror)
         if (ierror /= 0) then
            call mess(LEVEL_ERROR, 'ImmersedBoundaryMergeAreaFrac: merged region of flow cell could not be clipped, cell ', t)
            error_code = 1
            cycle
         end if
         call move_alloc(next_x, region_x)
         call move_alloc(next_y, region_y)
         n_region = n_next
      end do

      if (error_code == 0) then
         call ibm_clip_region_by_solids(region_x, region_y, n_region, polygons, snap_tol, wet_x, wet_y, n_wet, ierror)
         if (ierror /= 0) then
            call mess(LEVEL_ERROR, 'ImmersedBoundaryMergeAreaFrac: merged wet region is invalid or disconnected for flow cell ', t)
            error_code = 1
         end if
      end if

      if (error_code == 0) then
         do k = 1, n_wet
            k2 = k + 1
            if (k2 > n_wet) then
               k2 = 1
            end if
            wet_area = wet_area + wet_x(k) * wet_y(k2) - wet_x(k2) * wet_y(k)
         end do
         wet_area = 0.5_dp * abs(wet_area)
         if (n_wet < 3 .or. wet_area <= 0.0_dp) then
            call mess(LEVEL_ERROR, 'ImmersedBoundaryMergeAreaFrac: merged wet region has no area for flow cell ', t)
            error_code = 1
         end if
      end if

      if (error_code /= 0) then
         if (allocated(wet_x)) then
            deallocate (wet_x, wet_y)
         end if
         wet_area = 0.0_dp
      end if
      if (allocated(next_x)) then
         deallocate (next_x)
      end if
      if (allocated(next_y)) then
         deallocate (next_y)
      end if
      deallocate (in_group, region_x, region_y)
   end subroutine ibm_merged_wet_polygon

   !> Copy the merged target values of the owned cells to their ghost copies on the other ranks.
   subroutine ibm_share_merged_targets(is_target, field)
      use m_flowgeom, only: ndx
      use m_netw, only: nump
      use m_partitioninfo, only: ITYPE_Sall, update_ghosts

      logical, dimension(:), intent(in) :: is_target !< Owned merge targets.
      real(kind=dp), dimension(:), intent(inout) :: field !< Cell values to synchronise.

      real(kind=dp), allocatable :: value_send(:)
      integer :: n, ierror

      allocate (value_send(ndx))
      value_send = -1.0_dp
      do n = 1, nump
         if (is_target(n)) then
            value_send(n) = field(n)
         end if
      end do
      call update_ghosts(ITYPE_Sall, 1, ndx, value_send, ierror)
      do n = 1, nump
         if (value_send(n) >= 0.0_dp) then
            field(n) = value_send(n)
         end if
      end do
      deallocate (value_send)
   end subroutine ibm_share_merged_targets

   !> Copy the merged wet polygon of each owned merge target to its ghost copies.
   !!
   !! Ghost copies keep the shared merged area, so they need the matching polygon for the area consistency check.
   !! Every rank takes part in the exchange, so the vertex count is reduced to a common size first.
   subroutine ibm_share_merged_polygons(is_target)
      use m_flowgeom, only: ndx, nd
      use m_netw, only: nump
      use m_partitioninfo, only: ITYPE_Sall, update_ghosts, reduce_int_max

      logical, dimension(:), intent(in) :: is_target !< Owned merge targets.

      real(kind=dp), allocatable :: packed(:, :)
      integer, dimension(1) :: nvmax
      integer :: n, j, cnt, ierror

      nvmax(1) = 0
      do n = 1, nump
         if (is_target(n)) then
            nvmax(1) = max(nvmax(1), size(nd(n)%x))
         end if
      end do
      call reduce_int_max(1, nvmax)

      allocate (packed(1 + 2 * nvmax(1), ndx))
      packed = 0.0_dp
      do n = 1, nump
         if (is_target(n)) then
            cnt = size(nd(n)%x)
            packed(1, n) = real(cnt, kind=dp)
            do j = 1, cnt
               packed(1 + j, n) = nd(n)%x(j)
               packed(1 + nvmax(1) + j, n) = nd(n)%y(j)
            end do
         end if
      end do
      call update_ghosts(ITYPE_Sall, 1 + 2 * nvmax(1), ndx, packed, ierror)
      do n = 1, nump
         if (is_target(n)) then
            cycle
         end if
         cnt = nint(packed(1, n))
         if (cnt <= 0) then
            cycle
         end if
         if (allocated(nd(n)%x)) then
            deallocate (nd(n)%x)
         end if
         if (allocated(nd(n)%y)) then
            deallocate (nd(n)%y)
         end if
         allocate (nd(n)%x(cnt), nd(n)%y(cnt))
         nd(n)%x = packed(2:1 + cnt, n)
         nd(n)%y = packed(2 + nvmax(1):1 + nvmax(1) + cnt, n)
      end do
      deallocate (packed)
   end subroutine ibm_share_merged_polygons

   !> Subtract every solid from a region polygon. Returns the remaining wet polygon, or a non-zero error code.
   subroutine ibm_clip_region_by_solids(region_x, region_y, region_count, polygons, snap_tol, wet_x, wet_y, wet_count, &
                                        error_code)
      use precision, only: dp
      use m_tpoly, only: tpoly

      real(kind=dp), dimension(:), intent(in) :: region_x !< Region x coordinates.
      real(kind=dp), dimension(:), intent(in) :: region_y !< Region y coordinates.
      integer, intent(in) :: region_count !< Number of region vertices.
      type(tpoly), dimension(:), intent(in) :: polygons !< All solid components from Cutcelllist.
      real(kind=dp), intent(in) :: snap_tol !< Snapping tolerance for polygon clipping.
      real(kind=dp), dimension(:), allocatable, intent(out) :: wet_x !< Wet-polygon x coordinates.
      real(kind=dp), dimension(:), allocatable, intent(out) :: wet_y !< Wet-polygon y coordinates.
      integer, intent(out) :: wet_count !< Number of wet-polygon vertices.
      integer, intent(out) :: error_code !< Non-zero if clipping fails.

      real(kind=dp), dimension(:), allocatable :: next_x, next_y
      real(kind=dp) :: xmin, xmax, ymin, ymax
      integer :: p, n_next

      allocate (wet_x(region_count), wet_y(region_count))
      wet_x = region_x(1:region_count)
      wet_y = region_y(1:region_count)
      wet_count = region_count
      error_code = 0
      xmin = minval(wet_x)
      xmax = maxval(wet_x)
      ymin = minval(wet_y)
      ymax = maxval(wet_y)

      do p = 1, size(polygons)
         if (wet_count < 3) then
            exit
         end if
         if (polygons(p)%xmax < xmin - snap_tol .or. polygons(p)%xmin > xmax + snap_tol .or. &
             polygons(p)%ymax < ymin - snap_tol .or. polygons(p)%ymin > ymax + snap_tol) then
            cycle
         end if
         call ibm_subtract_solid_polygon(polygons(p), wet_x, wet_y, wet_count, snap_tol, next_x, next_y, n_next, &
                                         error_code)
         if (error_code /= 0) then
            return
         end if
         call move_alloc(next_x, wet_x)
         call move_alloc(next_y, wet_y)
         wet_count = n_next
      end do
   end subroutine ibm_clip_region_by_solids

   !> Remove link drop from a node's link list and append the links in add.
   subroutine ibm_node_replace_links(node, drop, add)
      use m_flowgeom, only: tnode

      type(tnode), intent(inout) :: node !< Node whose link list is updated.
      integer, intent(in) :: drop !< Link number to remove.
      integer, dimension(:), intent(in) :: add !< Signed link numbers to append.

      integer, dimension(:), allocatable :: kept
      integer :: i, n

      allocate (kept(node%lnx + size(add)))
      n = 0
      do i = 1, node%lnx
         if (abs(node%ln(i)) == drop) then
            cycle
         end if
         n = n + 1
         kept(n) = node%ln(i)
      end do
      kept(n + 1:n + size(add)) = add
      n = n + size(add)
      node%ln = kept(1:n)
      node%lnx = n
   end subroutine ibm_node_replace_links

end module m_cutcelwu
