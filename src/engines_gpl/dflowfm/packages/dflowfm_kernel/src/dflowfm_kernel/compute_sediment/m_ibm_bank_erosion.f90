module m_ibm_bank_erosion
   use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
   use precision, only: dp
   use m_flowparameters, only: ibm_bank_retreat_rate, ibm_bank_erodibility, ibm_bank_critical_shear, epshs, &
                               immersed_boundary_merge_area_frac
   use m_immersed_boundary, only: ibm_state, t_ibm_state, ibm_set_wet_link_metrics, ibm_set_perot_weights, &
                                  ibm_remap_water_volume
   use m_cutcelwu, only: t_ibm_clipped_mesh, ibm_clip_mesh, ibm_build_mesh_metrics, cutcelwu_install_merged_mesh, &
                         cutcelwu_restore_unmerged_state
   use m_tpoly, only: tpoly
   use messagehandling, only: LEVEL_INFO, LEVEL_FATAL, mess
   implicit none(type, external)
   private

   real(kind=dp), parameter :: bank_height = 3.0_dp
   real(kind=dp), parameter :: bank_porosity = 0.4_dp
   real(kind=dp), parameter :: update_interval = 120.0_dp ! Morphological seconds.

   public :: ibm_initialize_bank_retreat, ibm_update_bank_retreat

contains

   !> Initialize the serial, mixed-bed retreat prototype from the initial Cutcelllist and STM bed.
   subroutine ibm_initialize_bank_retreat()
      use bedcomposition_module, only: BED_MIXED
      use m_dad, only: dad_included
      use m_flowgeom, only: ndx2d, ndxi, lnx1d, ba, bl
      use m_missing, only: dmiss
      use m_netw, only: xk, yk, numk
      use m_sediment, only: stmpar
      use sediment_basics_module, only: TRA_BEDLOAD
      use unstruc_model, only: md_morphopol, md_restartfile
      use m_partitioninfo, only: jampi, numranks

      type(tpoly) :: solid
      integer :: p, a, b, j, edge
      real(kind=dp) :: xmin, xmax, ymin, ymax, tol

      if (max(ibm_bank_retreat_rate, ibm_bank_erodibility) <= 0.0_dp) then
         return
      end if
      if (len_trim(md_restartfile) > 0) then
         call mess(LEVEL_FATAL, 'IBM bank retreat does not support restart files: the moved bank position is not stored.')
         return
      end if
      if (jampi == 1 .and. numranks > 1) then
         call mess(LEVEL_FATAL, 'IBM bank retreat supports serial runs only.')
         return
      end if
      if (ndxi /= ndx2d .or. lnx1d /= 0 .or. dad_included .or. stmpar%lsedtot /= 1 .or. &
          stmpar%lsedsus /= 0 .or. stmpar%sedpar%tratyp(1) /= TRA_BEDLOAD .or. &
          stmpar%morlyr%settings%iunderlyr /= BED_MIXED .or. .not. stmpar%morpar%bedupd .or. &
          .not. stmpar%morpar%cmpupd .or. .not. stmpar%sedpar%cmpupdfrac(1) .or. stmpar%morpar%varyingmorfac .or. &
          stmpar%morpar%duneavalan .or. len_trim(md_morphopol) > 0) then
         call mess(LEVEL_FATAL, 'IBM bank retreat requires a 2D mixed bed, one bedload fraction, bed and composition updates, '// &
                   'constant MorFac and no dredging, dune avalanching or Morphopol mask.')
         return
      end if
      if (.not. allocated(ibm_state%bank_polygon)) then
         call mess(LEVEL_FATAL, 'IBM bank retreat requires initial solid polygons in Cutcelllist.')
         return
      end if
      if (any(.not. ieee_is_finite(bl(1:ndx2d))) .or. any(bl(1:ndx2d) <= dmiss)) then
         call mess(LEVEL_FATAL, 'IBM bank retreat requires bed levels in all cells, including under the initial banks.')
         return
      end if

      xmin = minval(xk(1:numk))
      xmax = maxval(xk(1:numk))
      ymin = minval(yk(1:numk))
      ymax = maxval(yk(1:numk))
      tol = 1.0e-8_dp * min(ibm_state%grid%dx, ibm_state%grid%dy)
      allocate (ibm_state%bank_initial_y(size(ibm_state%bank_polygon)))
      do p = 1, size(ibm_state%bank_polygon)
         solid = ibm_state%bank_polygon(p)
         if (solid%len < 4) then
            call mess(LEVEL_FATAL, 'IBM bank retreat requires a four-corner solid extending across the mesh in x.')
            return
         end if
         if (solid%len == 5) then
            if (hypot(solid%x(5) - solid%x(1), solid%y(5) - solid%y(1)) <= tol) then
               solid%len = 4
            end if
         end if
         edge = 0
         if (solid%len == 4) then
            do a = 1, 4
               b = modulo(a, 4) + 1
               if (abs(min(solid%x(a), solid%x(b)) - xmin) > tol .or. &
                   abs(max(solid%x(a), solid%x(b)) - xmax) > tol) then
                  cycle
               end if
               if (min(solid%y(a), solid%y(b)) > ymin + tol .and. max(solid%y(a), solid%y(b)) < ymax - tol) then
                  if (edge /= 0) then
                     exit
                  end if
                  edge = a
               end if
            end do
            if (a <= 4) then
               edge = 0
            end if
         end if
         if (edge == 0) then
            call mess(LEVEL_FATAL, 'IBM bank retreat requires one interior bank edge spanning the x extent of the mesh.')
            return
         end if

         a = modulo(edge + 1, 4) + 1
         b = modulo(edge + 2, 4) + 1
         if (abs(solid%y(a) - solid%y(b)) > tol .or. &
             min(abs(solid%y(a) - ymin), abs(solid%y(a) - ymax)) > tol .or. &
             abs(min(solid%x(a), solid%x(b)) - xmin) > tol .or. abs(max(solid%x(a), solid%x(b)) - xmax) > tol) then
            call mess(LEVEL_FATAL, 'IBM bank retreat requires the opposite solid edge to follow a horizontal mesh boundary.')
            return
         end if

         ! Rotate the bank edge to vertices 1 and 3, with its movable midpoint at 2.
         associate (polygon => ibm_state%bank_polygon(p))
            a = edge
            b = modulo(edge, 4) + 1
            polygon%x = [solid%x(a), 0.5_dp * (solid%x(a) + solid%x(b)), (solid%x(modulo(edge + j - 1, 4) + 1), j=1, 3)]
            polygon%y = [solid%y(a), 0.5_dp * (solid%y(a) + solid%y(b)), (solid%y(modulo(edge + j - 1, 4) + 1), j=1, 3)]
            polygon%z = [solid%z(a), 0.5_dp * (solid%z(a) + solid%z(b)), (solid%z(modulo(edge + j - 1, 4) + 1), j=1, 3)]
            polygon%len = 5
            ibm_state%bank_initial_y(p) = polygon%y(2)
         end associate
      end do
      ibm_state%bank_substrate = stmpar%morlyr%state%bodsed(1, 1:ndx2d)
      if (allocated(ibm_state%merge_target)) then
         call pool_merged_bed_mass(ibm_state%ba_unmerged(1:ndx2d), ba(1:ndx2d), ibm_state%merge_target(1:ndx2d), &
                                   stmpar%morlyr%state%bodsed(1, 1:ndx2d))
      end if
      ibm_state%bank_initial_mass = sum(stmpar%morlyr%state%bodsed(1, 1:ndx2d) * ba(1:ndx2d))
   end subroutine ibm_initialize_bank_retreat

   !> Advance prescribed or excess-shear retreat after the regular STM bed update.
   subroutine ibm_update_bank_retreat(dtmor, allow_retreat)
      use m_flow, only: s1, hs, q1, qa, u1, u0, hu, au
      use m_flowgeom, only: acl, ba, bare, bai, ba_mor, bai_mor, bl, csu, dxi, ln, lnx, lnxi, nd, ndx, ndx2d, &
                            kfs, snu, wu, wu_mor, wcx1, wcy1, wcx2, wcy2, xz, yz
      use m_fm_erosed, only: blchg, dbodsd, e_sbn, ln_mor, nd_mor, rhosol, taub
      use m_flowtimes, only: time1
      use m_sediment, only: kcsmor, stmpar
      use m_transport, only: numconst
      use m_allocate_linktocenterweights, only: allocatelinktocenterweights
      use m_setlinktocenterweights, only: setlinktocenterweights
      use m_solve_guus, only: reducept

      real(kind=dp), intent(in) :: dtmor !< Eligible morphological time step [s].
      logical, intent(in) :: allow_retreat !< Both bed and sediment transport updates have started.

      type(tpoly), allocatable, dimension(:) :: polygons
      type(t_ibm_clipped_mesh) :: clipped
      type(t_ibm_state) :: candidate
      logical, allocatable, dimension(:) :: pending, patch, was_wet
      real(kind=dp), allocatable, dimension(:) :: deposit, sweep, mass_old, mass_new, bed_new, stage_new, reference_stage
      integer, allocatable, dimension(:) :: queue, saved_kfs
      real(kind=dp) :: tol, spacing, density, swept_mass, exposed_mass, residual_mass, residual_water, residual, ratio
      real(kind=dp) :: recipient_area, donor_stage, mass_per_area, dx, dy, displacement
      integer :: n, neighbor, target, p, L, i, j, first, last, error_index, new_cells, new_links
      logical :: valid, moved, merged, topology_changed
      character(len=256) :: reason
      character(len=320) :: report
      real(kind=dp) :: unmerge_residual, merge_residual

      if (.not. allocated(ibm_state%bank_substrate) .or. dtmor <= 0.0_dp) then
         return
      end if
      if (numconst > 0) then
         call mess(LEVEL_FATAL, 'IBM bank retreat does not support water-column constituents.')
         return
      end if
      ibm_state%bank_bedload_flux = ibm_state%bank_bedload_flux + dtmor * sum(e_sbn(lnxi + 1:lnx, 1) * wu_mor(lnxi + 1:lnx))
      if (ibm_state%bank_solid_mass <= 0.0_dp) then
         ! Before the first move, static IBM uses the full-cell reciprocal in the STM flux divergence.
         do i = 1, ibm_state%ncut
            n = ibm_state%cut(i)%k
            if (bai_mor(n) > 0.0_dp) then
               ibm_state%bank_stm_area_bias = ibm_state%bank_stm_area_bias + dbodsd(1, n) * (ba_mor(n) - 1.0_dp / bai_mor(n))
            end if
         end do
      end if
      if (.not. allow_retreat) then
         return
      end if
      ibm_state%bank_elapsed = ibm_state%bank_elapsed + dtmor
      if (ibm_state%bank_elapsed < update_interval) then
         return
      end if
      spacing = min(ibm_state%grid%dx, ibm_state%grid%dy)
      tol = 1.0e-8_dp * spacing
      polygons = ibm_state%bank_polygon
      do p = 1, size(polygons)
         call propose_retreat(polygons(p), spacing, tol, taub)
      end do
      ibm_state%bank_elapsed = 0.0_dp
      moved = any(abs([(polygons(p)%y(2) - ibm_state%bank_polygon(p)%y(2), p=1, size(polygons))]) > tol)
      if (.not. moved) then
         return
      end if
      call ibm_clip_mesh(polygons, clipped, valid, reason)
      if (.not. valid) then
         call mess(LEVEL_FATAL, 'IBM bank retreat: '//trim(reason))
         return
      end if
      if (any(abs(wu(lnxi + 1:lnx) - clipped%width(lnxi + 1:lnx)) > tol)) then
         call mess(LEVEL_FATAL, 'IBM bank retreat cannot change open-boundary face widths.')
         return
      end if
      merged = immersed_boundary_merge_area_frac > 0.0_dp .and. allocated(ibm_state%merge_target)
      density = stmpar%morlyr%settings%rhofrac(1)
      unmerge_residual = 0.0_dp
      if (merged) then
         ! Return merged groups to their pre-move cells, so the retreat sees the unmerged geometry of the current bank.
         call ibm_unmerge_bank_groups(ibm_state%merge_target(1:ndx2d), ba(1:ndx2d), ibm_state%ba_unmerged(1:ndx2d), density, &
                                      stmpar%morlyr%state%bodsed(1, 1:ndx2d), bl(1:ndx2d), s1(1:ndx2d), blchg(1:ndx2d), &
                                      unmerge_residual, valid, reason)
         if (.not. valid) then
            call mess(LEVEL_FATAL, 'IBM bank retreat could not unmerge small cells: '//trim(reason))
            return
         end if
         call cutcelwu_restore_unmerged_state()
      end if
      sweep = clipped%wet_area - ibm_state%ba_wet(1:ndx2d)
      if (any(sweep < -tol * spacing) .or. any(clipped%area < ba(1:ndx2d) - tol * spacing)) then
         call mess(LEVEL_FATAL, 'IBM bank retreat cannot remove previously active area.')
         return
      end if
      candidate = ibm_state
      candidate%bank_water_residual = candidate%bank_water_residual + unmerge_residual
      call ibm_build_mesh_metrics(candidate, valid, error_index, reason, clipped)
      if (valid) then
         call ibm_set_wet_link_metrics(ln, xz, yz, csu, snu, clipped%width, acl, dxi, candidate, valid, error_index, reason)
      end if
      if (.not. valid) then
         write (report, '(a,i0,2a)') 'IBM bank retreat geometry error at index ', error_index, ': ', trim(reason)
         call mess(LEVEL_FATAL, trim(report))
         return
      end if

      allocate (deposit(ndx2d), mass_new(ndx2d), stage_new(ndx2d), patch(ndx2d), queue(ndx2d))
      deposit = 0.0_dp
      mass_old = stmpar%morlyr%state%bodsed(1, 1:ndx2d)
      reference_stage = s1(1:ndx2d)
      was_wet = ba(1:ndx2d) > 0.0_dp .and. s1(1:ndx2d) - bl(1:ndx2d) > epshs
      pending = abs(sweep) > tol * spacing .or. abs(clipped%area - ba(1:ndx2d)) > tol * spacing
      do n = 1, ndx2d
         if (sweep(n) <= tol * spacing) then
            cycle
         end if
         recipient_area = 0.0_dp
         donor_stage = 0.0_dp
         if (was_wet(n) .and. kcsmor(n) == 1) then
            recipient_area = clipped%area(n)
            donor_stage = recipient_area * s1(n)
         end if
         do i = 1, nd(n)%lnx
            L = abs(nd(n)%ln(i))
            neighbor = sum(ln(:, L)) - n
            if (neighbor > ndx2d .or. clipped%width(L) <= tol) then
               cycle
            end if
            if (was_wet(neighbor) .and. kcsmor(neighbor) == 1) then
               pending(neighbor) = .true.
               recipient_area = recipient_area + clipped%area(neighbor)
               donor_stage = donor_stage + clipped%area(neighbor) * s1(neighbor)
            end if
         end do
         if (recipient_area <= tol * spacing) then
            call mess(LEVEL_FATAL, 'IBM bank retreat has no adjacent wet sediment recipient at cell ', n)
            return
         end if
         if (.not. was_wet(n)) then
            reference_stage(n) = donor_stage / recipient_area
         end if
         ! Deposit a uniform thickness across the eligible footprint, not into a single cut-cell sliver.
         mass_per_area = sweep(n) * bank_height * (1.0_dp - bank_porosity) * rhosol(1) / recipient_area
         if (was_wet(n) .and. kcsmor(n) == 1) then
            deposit(n) = deposit(n) + mass_per_area * clipped%area(n)
         end if
         do i = 1, nd(n)%lnx
            L = abs(nd(n)%ln(i))
            target = sum(ln(:, L)) - n
            if (target > ndx2d .or. clipped%width(L) <= tol) then
               cycle
            end if
            if (was_wet(target) .and. kcsmor(target) == 1) then
               deposit(target) = deposit(target) + mass_per_area * clipped%area(target)
            end if
         end do
      end do

      ! The exposed footprint receives its reserved substrate, not the evolved mass density of the old wet bed.
      bed_new = bl(1:ndx2d)
      mass_new = mass_old
      where (pending .and. clipped%area > 0.0_dp)
         mass_new = (mass_old * ba(1:ndx2d) + ibm_state%bank_substrate * (clipped%area - ba(1:ndx2d)) + deposit) / clipped%area
         bed_new = bed_new + (mass_new - mass_old) / density
      end where
      swept_mass = sum(sweep, mask=sweep > tol * spacing) * bank_height * (1.0_dp - bank_porosity) * rhosol(1)
      exposed_mass = sum(ibm_state%bank_substrate * (clipped%area - ba(1:ndx2d)), mask=pending)
      residual_mass = sum(mass_new * clipped%area - mass_old * ba(1:ndx2d)) - exposed_mass - swept_mass
      if (.not. ieee_is_finite(residual_mass) .or. abs(residual_mass) > 1.0e-9_dp * max(swept_mass, 1.0_dp)) then
         call mess(LEVEL_FATAL, 'IBM bank retreat failed the bed mass budget [kg]: ', residual_mass)
         return
      end if
      residual_water = 0.0_dp
      do n = 1, ndx2d
         if (.not. pending(n)) then
            cycle
         end if
         patch = .false.
         pending(n) = .false.
         patch(n) = .true.
         first = 1
         last = 1
         queue(1) = n
         do while (first <= last)
            i = queue(first)
            first = first + 1
            do j = 1, nd(i)%lnx
               L = abs(nd(i)%ln(j))
               neighbor = sum(ln(:, L)) - i
               if (neighbor > ndx2d .or. clipped%width(L) <= tol) then
                  cycle
               end if
               if (pending(neighbor)) then
                  last = last + 1
                  queue(last) = neighbor
                  pending(neighbor) = .false.
                  patch(neighbor) = .true.
               end if
            end do
         end do
         call ibm_remap_water_volume(ba(1:ndx2d), clipped%area, bl(1:ndx2d), s1(1:ndx2d), reference_stage, &
                                     patch, stage_new, residual, valid, reason, bed_after=bed_new)
         if (.not. valid) then
            call mess(LEVEL_FATAL, 'IBM bank retreat could not conserve water: '//trim(reason))
            return
         end if
         ! Keep earlier, disjoint patch results in the reference array until the move is accepted.
         where (patch)
            reference_stage = stage_new
         end where
         residual_water = residual_water + residual
      end do

      new_cells = count(clipped%area > 0.0_dp .and. ba(1:ndx2d) <= 0.0_dp)
      new_links = count(clipped%width(1:lnxi) > tol .and. wu(1:lnxi) <= tol)
      do L = 1, lnxi
         if (clipped%width(L) <= tol .or. wu(L) <= tol) then
            u0(L) = 0.0_dp
            u1(L) = 0.0_dp
            q1(L) = 0.0_dp
            qa(L) = 0.0_dp
            au(L) = 0.0_dp
            hu(L) = 0.0_dp
         else
            ratio = clipped%width(L) / wu(L)
            au(L) = au(L) * ratio
            u0(L) = u0(L) / ratio
            u1(L) = u1(L) / ratio
         end if
      end do
      candidate%bank_polygon = polygons
      candidate%bank_solid_mass = candidate%bank_solid_mass + swept_mass
      candidate%bank_exposed_mass = candidate%bank_exposed_mass + exposed_mass
      candidate%bank_water_residual = candidate%bank_water_residual + residual_water
      ibm_state = candidate
      call cutcelwu_install_merged_mesh(clipped, polygons, during_initialization=.false., topology_changed=topology_changed)
      if (merged) then
         ! Merged links and areas differ from the clip, so the metrics are rebuilt from the installed mesh.
         call ibm_build_mesh_metrics(ibm_state, valid, error_index, reason)
         if (valid) then
            call ibm_set_wet_link_metrics(ln, xz, yz, csu, snu, wu(1:lnx), acl, dxi, ibm_state, valid, error_index, reason)
         end if
         if (.not. valid) then
            write (report, '(a,i0,2a)') 'IBM bank retreat merged geometry error at index ', error_index, ': ', trim(reason)
            call mess(LEVEL_FATAL, trim(report))
            return
         end if
         do L = 1, lnxi
            if (wu(L) <= tol) then
               u0(L) = 0.0_dp
               u1(L) = 0.0_dp
               q1(L) = 0.0_dp
               qa(L) = 0.0_dp
               au(L) = 0.0_dp
               hu(L) = 0.0_dp
            end if
         end do
      end if
      saved_kfs = kfs
      kfs = 0
      where (clipped%cut)
         kfs(1:ndx2d) = 1
      end where
      if (merged) then
         where (ibm_state%merge_target(1:ndx2d) > 0)
            kfs(1:ndx2d) = 0
         end where
      end if
      call allocatelinktocenterweights()
      call setlinktocenterweights()
      kfs = saved_kfs
      call ibm_set_perot_weights(ln, wu, wcx1, wcy1, wcx2, wcy2, ibm_state, valid, error_index, reason)
      if (.not. valid) then
         call mess(LEVEL_FATAL, 'IBM bank retreat: '//trim(reason))
         return
      end if
      if (merged) then
         ! Move the moved-bank water and bed mass of each group onto its merge target, as at initialization.
         call ibm_remerge_bank_groups(ibm_state%merge_target(1:ndx2d), clipped%area(1:ndx2d), ba(1:ndx2d), density, &
                                      bed_new, reference_stage, mass_new, merge_residual, valid, reason)
         if (.not. valid) then
            call mess(LEVEL_FATAL, 'IBM bank retreat could not merge small cells: '//trim(reason))
            return
         end if
         ibm_state%bank_water_residual = ibm_state%bank_water_residual + merge_residual
      end if

      s1(1:ndx2d) = max(reference_stage, bed_new)
      blchg(1:ndx2d) = blchg(1:ndx2d) + bed_new - bl(1:ndx2d)
      bl(1:ndx2d) = bed_new
      hs(1:ndx2d) = s1(1:ndx2d) - bed_new
      stmpar%morlyr%state%bodsed(1, 1:ndx2d) = mass_new
      stmpar%morlyr%state%dpsed(1:ndx2d) = mass_new / density
      ba_mor(1:ndx2d) = ba(1:ndx2d)
      bai_mor(1:ndx2d) = bai(1:ndx2d)
      wu_mor = wu
      if (allocated(bare)) then
         bare(1:ndx2d) = ba(1:ndx2d)
      end if
      ! Merges rewire link ends and empty the source cells, so the morphology connectivity must follow the installed mesh.
      ln_mor = ln
      nd_mor = nd
      if (topology_changed) then
         call reducept(ndx, lnx)
      end if
      write (report, '(a,f12.2,6(a,es15.7))') 'IBM bank retreat t[s]=', time1, &
         ' sweep[m2]=', sum(sweep), ' mass[kg]=', swept_mass, ' total[kg]=', ibm_state%bank_solid_mass, &
         ' water residual[m3]=', residual_water, ' bed residual[kg]=', residual_mass, ' floor[m2]=', ibm_state%area_deficit
      call mess(LEVEL_INFO, trim(report))
      write (report, '(a,i0,a,i0,5(a,es15.7))') 'IBM bank budget: opened cells=', new_cells, ' links=', new_links, &
         ' substrate[kg]=', ibm_state%bank_exposed_mass, &
         ' bedload in[kg]=', ibm_state%bank_bedload_flux, ' STM area bias[kg]=', ibm_state%bank_stm_area_bias, &
         ' total water residual[m3]=', ibm_state%bank_water_residual, &
         ' total bed residual[kg]=', sum(mass_new * ba(1:ndx2d)) - ibm_state%bank_initial_mass - &
         ibm_state%bank_solid_mass - ibm_state%bank_exposed_mass - ibm_state%bank_bedload_flux - ibm_state%bank_stm_area_bias
      call mess(LEVEL_INFO, trim(report))
      do p = 1, size(polygons)
         dx = polygons(p)%x(3) - polygons(p)%x(1)
         dy = polygons(p)%y(3) - polygons(p)%y(1)
         displacement = abs(polygons(p)%y(2) - ibm_state%bank_initial_y(p)) * abs(dx) / hypot(dx, dy)
         write (report, '(a,i0,a,f14.8)') 'IBM bank midpoint normal retreat [m], bank ', p, ': ', displacement
         call mess(LEVEL_INFO, trim(report))
      end do
   end subroutine ibm_update_bank_retreat

   !> Pool the bed mass of each initially merged group into its target, so the merged mesh keeps the pre-merge total.
   subroutine pool_merged_bed_mass(area_unmerged, area_merged, merge_target, bed_mass)
      real(kind=dp), dimension(:), intent(in) :: area_unmerged !< Pre-merge storage areas.
      real(kind=dp), dimension(:), intent(in) :: area_merged !< Storage areas after merging.
      integer, dimension(:), intent(in) :: merge_target !< Merge target of each source cell, zero otherwise.
      real(kind=dp), dimension(:), intent(inout) :: bed_mass !< Bed mass per unit merged area.
      real(kind=dp), allocatable, dimension(:) :: pooled
      logical, allocatable, dimension(:) :: is_target
      integer :: s, t

      allocate (pooled(size(merge_target)), is_target(size(merge_target)))
      pooled = 0.0_dp
      is_target = .false.
      do s = 1, size(merge_target)
         t = merge_target(s)
         if (t <= 0) then
            cycle
         end if
         pooled(t) = pooled(t) + bed_mass(s) * area_unmerged(s)
         is_target(t) = .true.
      end do
      do t = 1, size(merge_target)
         if (.not. is_target(t)) then
            cycle
         end if
         pooled(t) = pooled(t) + bed_mass(t) * area_unmerged(t)
         if (area_merged(t) > 0.0_dp) then
            bed_mass(t) = pooled(t) / area_merged(t)
         end if
      end do
   end subroutine pool_merged_bed_mass

   !> Return every merged group to its pre-merge cells before a bank move, conserving group bed mass and water volume.
   !!
   !! Each group's mass is spread uniformly per unit pre-merge area. The bed moves with the mass, so each cell keeps its
   !! bed-to-mass offset. The water volume is remapped on the pre-merge cell areas at a common level.
   subroutine ibm_unmerge_bank_groups(merge_target, area_merged, area_unmerged, density, bed_mass, bed, stage, blchg, &
                                      water_residual, valid, reason)
      integer, dimension(:), intent(in) :: merge_target !< Merge target of each source cell, zero otherwise.
      real(kind=dp), dimension(:), intent(in) :: area_merged !< Storage areas while merged.
      real(kind=dp), dimension(:), intent(in) :: area_unmerged !< Pre-merge storage areas.
      real(kind=dp), intent(in) :: density !< Bed-mass to bed-level conversion density.
      real(kind=dp), dimension(:), intent(inout) :: bed_mass !< Bed mass per unit storage area.
      real(kind=dp), dimension(:), intent(inout) :: bed !< Bed levels.
      real(kind=dp), dimension(:), intent(inout) :: stage !< Water levels.
      real(kind=dp), dimension(:), intent(inout) :: blchg !< Cumulative bed level change.
      real(kind=dp), intent(out) :: water_residual !< Water volume change of the remapped groups.
      logical, intent(out) :: valid !< Whether every group was remapped.
      character(len=*), intent(out) :: reason !< Failure explanation, empty on success.

      logical, allocatable, dimension(:) :: group, done
      real(kind=dp), allocatable, dimension(:) :: bed_new, stage_new, reference
      real(kind=dp) :: group_mass, group_area, mass_per_area, residual
      integer :: s, t
      logical :: remap_valid
      character(len=256) :: remap_reason

      valid = .true.
      reason = ''
      water_residual = 0.0_dp
      allocate (group(size(merge_target)), done(size(merge_target)), bed_new(size(bed)), stage_new(size(bed)), reference(size(bed)))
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
         group = merge_target == t
         group(t) = .true.
         group_mass = bed_mass(t) * area_merged(t)
         group_area = sum(area_unmerged, mask=group)
         if (group_area <= 0.0_dp) then
            valid = .false.
            reason = 'merged group has no pre-merge storage area'
            return
         end if
         mass_per_area = group_mass / group_area
         bed_new = bed
         where (group)
            bed_new = bed + (mass_per_area - bed_mass) / density
         end where
         reference = stage
         where (group)
            reference = stage(t)
         end where
         call ibm_remap_water_volume(area_merged, area_unmerged, bed, stage, reference, group, stage_new, residual, &
                                     remap_valid, remap_reason, bed_after=bed_new)
         if (.not. remap_valid) then
            valid = .false.
            reason = remap_reason
            return
         end if
         water_residual = water_residual + residual
         where (group)
            stage = stage_new
            blchg = blchg + bed_new - bed
            bed = bed_new
            bed_mass = mass_per_area
         end where
      end do
   end subroutine ibm_unmerge_bank_groups

   !> Merge the water volume and bed mass of each group into its target for the merged geometry after a bank move.
   subroutine ibm_remerge_bank_groups(merge_target, area_clipped, area_merged, density, bed, stage, bed_mass, water_residual, &
                                      valid, reason)
      integer, dimension(:), intent(in) :: merge_target !< Merge target of each source cell, zero otherwise.
      real(kind=dp), dimension(:), intent(in) :: area_clipped !< Storage areas before merging, on the new bank position.
      real(kind=dp), dimension(:), intent(in) :: area_merged !< Storage areas after merging.
      real(kind=dp), intent(in) :: density !< Bed-mass to bed-level conversion density.
      real(kind=dp), dimension(:), intent(inout) :: bed !< Bed levels, before merging on input.
      real(kind=dp), dimension(:), intent(inout) :: stage !< Water levels, before merging on input.
      real(kind=dp), dimension(:), intent(inout) :: bed_mass !< Bed mass per unit storage area.
      real(kind=dp), intent(out) :: water_residual !< Water volume change of the remapped groups.
      logical, intent(out) :: valid !< Whether every group was remapped.
      character(len=*), intent(out) :: reason !< Failure explanation, empty on success.

      logical, allocatable, dimension(:) :: group, done
      real(kind=dp), allocatable, dimension(:) :: bed_new, stage_new, reference
      real(kind=dp) :: group_mass, mass_target, residual
      integer :: s, t
      logical :: remap_valid
      character(len=256) :: remap_reason

      valid = .true.
      reason = ''
      water_residual = 0.0_dp
      allocate (group(size(merge_target)), done(size(merge_target)), bed_new(size(bed)), stage_new(size(bed)), reference(size(bed)))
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
         group = merge_target == t
         group(t) = .true.
         if (area_merged(t) <= 0.0_dp) then
            valid = .false.
            reason = 'merged group target has no storage area'
            return
         end if
         group_mass = sum(bed_mass * area_clipped, mask=group)
         mass_target = group_mass / area_merged(t)
         bed_new = bed
         bed_new(t) = bed(t) + (mass_target - bed_mass(t)) / density
         reference = stage
         where (group)
            reference = stage(t)
         end where
         call ibm_remap_water_volume(area_clipped, area_merged, bed, stage, reference, group, stage_new, residual, &
                                     remap_valid, remap_reason, bed_after=bed_new)
         if (.not. remap_valid) then
            valid = .false.
            reason = remap_reason
            return
         end if
         water_residual = water_residual + residual
         where (group)
            stage = stage_new(t)
         end where
         bed = bed_new
         bed_mass(t) = mass_target
      end do
   end subroutine ibm_remerge_bank_groups

   subroutine propose_retreat(polygon, spacing, tol, shear)
      use m_flow, only: hs
      use m_fm_erosed, only: rhosol

      type(tpoly), intent(inout) :: polygon
      real(kind=dp), intent(in) :: spacing, tol
      real(kind=dp), dimension(:), intent(in) :: shear
      real(kind=dp) :: dy, dx, distance, speed, weight, sum_weight, tau, direction
      integer :: i, cell
      integer, parameter :: midpoint = 2

      speed = ibm_bank_retreat_rate
      if (ibm_bank_erodibility > 0.0_dp) then
         tau = 0.0_dp
         sum_weight = 0.0_dp
         do i = 1, ibm_state%ncut
            associate (cut => ibm_state%cut(i))
               cell = cut%k
               distance = hypot(sum(cut%xbi) * 0.5_dp - polygon%x(midpoint), sum(cut%ybi) * 0.5_dp - polygon%y(midpoint))
               if (distance > 2.0_dp * spacing .or. hs(cell) <= epshs) then
                  cycle
               end if
               weight = cut%seg_len * cut%area_frac
               sum_weight = sum_weight + weight
               tau = tau + weight * shear(cell)
            end associate
         end do
         if (sum_weight <= tol) then
            return
         end if
         speed = ibm_bank_erodibility * max(tau / sum_weight - ibm_bank_critical_shear, 0.0_dp) / &
                 (rhosol(1) * (1.0_dp - bank_porosity))
      end if
      dx = polygon%x(3) - polygon%x(1)
      dy = polygon%y(3) - polygon%y(1)
      direction = sign(1.0_dp, polygon%y(4) - polygon%y(midpoint))
      distance = min(speed * ibm_state%bank_elapsed * hypot(dx, dy) / abs(dx), 0.1_dp * spacing, &
                     max(0.0_dp, abs(polygon%y(4) - polygon%y(midpoint)) - tol))
      if (distance <= tol) then
         return
      end if
      polygon%y(midpoint) = polygon%y(midpoint) + direction * distance
      polygon%ymin = minval(polygon%y)
      polygon%ymax = maxval(polygon%y)
   end subroutine propose_retreat

end module m_ibm_bank_erosion
