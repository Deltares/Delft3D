module test_pillar
   use assertions_gtest
   use precision, only: dp
   use m_file_helpers, only: create_file

   implicit none(type, external)
   private
   public :: test_pillar_orientation_invariant

contains

   !$gtest
   !> The same flow setup must produce the same water levels for either pillar orientation.
   subroutine test_pillar_orientation_invariant() bind(C)
      use unstruc_api, only: init_core, api_loadmodel, flowinit, flowfinalize
      use fm_external_forcings_data, only: Cpil
      use dfm_error, only: DFM_NOERR
      use m_partitioninfo, only: jampi, numranks, my_rank
      use unstruc_display, only: jagui

      real(kind=dp), dimension(:), allocatable :: waterlevel_sn, waterlevel_we, waterlevel_swirl
      integer :: status, stop_requested, step
      logical :: success

      jampi = 0
      numranks = 1
      my_rank = 0
      jagui = 0
      call create_pillar_inputs()
      call init_core()

      call api_loadmodel("pillar_sn.mdu")
      status = flowinit()
      if (.not. f90_assert_eq(status, DFM_NOERR, "The north-south pillar model must initialize")) then
         return
      end if
      if (.not. assert_pillars_active()) then
         call flowfinalize()
         return
      end if
      call run_model(waterlevel_sn, success)
      call flowfinalize()
      if (.not. f90_assert_true(success, "The north-south pillar model must reach its end time")) then
         return
      end if

      call api_loadmodel("pillar_we.mdu")
      status = flowinit()
      if (.not. f90_assert_eq(status, DFM_NOERR, "The west-east pillar model must initialize")) then
         return
      end if
      if (.not. assert_pillars_active()) then
         call flowfinalize()
         return
      end if
      call run_model(waterlevel_we, success)
      call flowfinalize()
      if (.not. f90_assert_true(success, "The west-east pillar model must reach its end time")) then
         return
      end if 
       
      if (.not. f90_assert_eq(size(waterlevel_sn), size(waterlevel_we), "Both models must use the same flow grid")) then
         return
      end if
      call f90_expect_near(waterlevel_sn, waterlevel_we, 1.0e-5_dp, &
                           "Water levels must be independent of pillar orientation")

                           
      call api_loadmodel("pillar_swirl.mdu")
      status = flowinit()
      if (.not. f90_assert_eq(status, DFM_NOERR, "The swirl pillar model must initialize")) then
         return
      end if
      if (.not. assert_pillars_active()) then
         call flowfinalize()
         return
      end if
      call run_model(waterlevel_swirl, success)
      call flowfinalize()
      if (.not. f90_assert_true(success, "The swirl pillar model must reach its end time")) then
         return
      end if 

   end subroutine test_pillar_orientation_invariant

   !$gtest
   !> The same flow setup must produce the same water levels for either pillar orientation on a rotated grid.
   subroutine test_pillar_rotated_grid_orientation_invariant() bind(C)
      use unstruc_api, only: init_core, api_loadmodel, flowinit, flowfinalize
      use fm_external_forcings_data, only: Cpil
      use dfm_error, only: DFM_NOERR
      use m_partitioninfo, only: jampi, numranks, my_rank
      use unstruc_display, only: jagui

      real(kind=dp), dimension(:), allocatable :: waterlevel_sn, waterlevel_we
      integer :: status, stop_requested, step
      logical :: success

      jampi = 0
      numranks = 1
      my_rank = 0
      jagui = 0
      call create_pillar_inputs_rotated()
      call init_core()

      call api_loadmodel("pillar_rotated_sn.mdu")
      status = flowinit()
      if (.not. f90_assert_eq(status, DFM_NOERR, "The north-south pillar model must initialize")) then
         return
      end if
      if (.not. assert_pillars_active()) then
         call flowfinalize()
         return
      end if
      call run_model(waterlevel_sn, success)
      call flowfinalize()
      if (.not. f90_assert_true(success, "The north-south pillar model must reach its end time")) then
         return
      end if

      call api_loadmodel("pillar_rotated_we.mdu")
      status = flowinit()
      if (.not. f90_assert_eq(status, DFM_NOERR, "The west-east pillar model must initialize")) then
         return
      end if
      if (.not. assert_pillars_active()) then
         call flowfinalize()
         return
      end if
      call run_model(waterlevel_we, success)
      call flowfinalize()
      if (.not. f90_assert_true(success, "The west-east pillar model must reach its end time")) then
         return
      end if 
       
      if (.not. f90_assert_eq(size(waterlevel_sn), size(waterlevel_we), "Both models must use the same flow grid")) then
         return
      end if
      call f90_expect_near(waterlevel_sn, waterlevel_we, 1.0e-5_dp, &
                           "Water levels must be independent of pillar orientation")
   end subroutine test_pillar_rotated_grid_orientation_invariant

   !> Check that each generated input actually initialized pillar drag.
   logical function assert_pillars_active()
      use fm_external_forcings_data, only: Cpil

      assert_pillars_active = .false.
      if (.not. f90_assert_true(allocated(Cpil), "Pillar drag coefficients must be allocated")) then
         return
      end if
      if (.not. f90_assert_true(any(abs(Cpil) > 0.0_dp), "Pillar drag must be active")) then
         return
      end if
      assert_pillars_active = .true.
   end function assert_pillars_active

   subroutine run_model(waterlevel, success)
      use unstruc_api, only: flowstep
      use m_flowtimes, only: time_user, tstop_user
      use m_flow, only: s1
      use m_flowgeom, only: ndx
      use dfm_error, only: DFM_NOERR
      use precision, only: dp

      real(kind=dp), dimension(:), allocatable, intent(out) :: waterlevel
      logical, intent(out) :: success
      integer :: status, stop_requested, step

      success = .false.
      do step = 1, 4000
         if (time_user >= tstop_user) then
            exit
         end if
         call flowstep(stop_requested, status)
         if (.not. f90_assert_eq(status, DFM_NOERR, "The model timestep must succeed")) then
            return
         end if
         if (.not. f90_assert_eq(stop_requested, 0, "The model must reach the requested end time")) then
            return
         end if
      end do
      call f90_expect_near(time_user, tstop_user, 1.0e-9_dp, "The model must reach its end time")

      allocate (waterlevel(ndx))
      waterlevel = s1(1:ndx)
      success = .true.
   end subroutine run_model

   subroutine create_pillar_inputs()
      implicit none
      call create_pillar_network("pillar_net.nc", 0.0_dp)
      call create_pillar_network("pillar_swirl_net.nc", 15.0_dp)
      call create_file("pillar_sn.pliz", [character(len=80) :: &
                       "L1", "3 4", "20.0 25.0 -999 -999", "25.0 25.0 5.0 1.0", "30.0 25.0 -999 -999"])
      call create_file("pillar_we.pliz", [character(len=80) :: &
                       "L1", "3 4", "25.0 20.0 -999 -999", "25.0 25.0 5.0 1.0", "25.0 30.0 -999 -999"])
      call create_pillar_mdu_file("pillar_sn.mdu",  "pillar_net.nc", "pillar_sn.pliz")
      call create_pillar_mdu_file("pillar_we.mdu", "pillar_net.nc", "pillar_we.pliz")
      call create_pillar_mdu_file("pillar_swirl.mdu",  "pillar_swirl_net.nc", "pillar_sn.pliz")
      call create_file("pillar.ext", [character(len=100) :: &
                       "[General]", "fileVersion = 2.01", "fileType = extForce", &
                       "[Boundary]", "quantity = dischargebnd", "locationFile = inflow.pli", "forcingFile = pillar.bc", &
                       "[Boundary]", "quantity = waterlevelbnd", "locationFile = outflow.pli", "forcingFile = pillar.bc"])
      call create_file("inflow.pli", ["inflow", "2 2", "0 0 inflow_0001", "0 50 inflow_0002"])
      call create_file("outflow.pli", ["outflow", "2 2", "50 0 outflow_0001", "50 50 outflow_0002"])
      call create_file("pillar.bc", [character(len=100) :: &
                       "[General]", "fileVersion = 1.01", "fileType = boundConds", &
                       "[Forcing]", "name = inflow_0001", "function = constant", "quantity = dischargebnd", "unit = m3/s", "50", &
                       "[Forcing]", "name = inflow_0002", "function = constant", "quantity = dischargebnd", "unit = m3/s", "50", &
                       "[Forcing]", "name = outflow_0001", "function = constant", "quantity = waterlevelbnd", "unit = m", "0", &
                       "[Forcing]", "name = outflow_0002", "function = constant", "quantity = waterlevelbnd", "unit = m", "0"])
   end subroutine create_pillar_inputs

   subroutine create_pillar_inputs_rotated()
      implicit none
      call create_rotated_pillar_network("pillar_rotated_net.nc")
      call create_pillar_mdu_file("pillar_rotated_sn.mdu",  "pillar_rotated_net.nc", "pillar_sn_rotated.pliz")
      call create_pillar_mdu_file("pillar_rotated_we.mdu", "pillar_rotated_net.nc", "pillar_we_rotated.pliz")
      call create_file("pillar_sn_rotated.pliz", [character(len=80) :: &
                       "L1", "3 4", "25.0 25.0 -999 -999", "30.0 25.0 5.0 1.0", "35.0 25.0 -999 -999"])
      call create_file("pillar_we_rotated.pliz", [character(len=80) :: &
                       "L1", "3 4", "30.0 20.0 -999 -999", "30.0 25.0 5.0 1.0", "30.0 30.0 -999 -999"])

      call create_file("pillar.ext", [character(len=100) :: &
                       "[General]", "fileVersion = 2.01", "fileType = extForce", &
                       "[Boundary]", "quantity = dischargebnd", "locationFile = inflow.pli", "forcingFile = pillar.bc", &
                       "[Boundary]", "quantity = waterlevelbnd", "locationFile = outflow.pli", "forcingFile = pillar.bc"])
      call create_file("inflow.pli", ["inflow", "2 2", "-5 0 inflow_0001", "-5 50 inflow_0002"])
      call create_file("outflow.pli", ["outflow", "2 2", "55 0 outflow_0001", "55 50 outflow_0002"])
      call create_file("pillar.bc", [character(len=100) :: &
                       "[General]", "fileVersion = 1.01", "fileType = boundConds", &
                       "[Forcing]", "name = inflow_0001", "function = constant", "quantity = dischargebnd", "unit = m3/s", "50", &
                       "[Forcing]", "name = inflow_0002", "function = constant", "quantity = dischargebnd", "unit = m3/s", "50", &
                       "[Forcing]", "name = outflow_0001", "function = constant", "quantity = waterlevelbnd", "unit = m", "0", &
                       "[Forcing]", "name = outflow_0002", "function = constant", "quantity = waterlevelbnd", "unit = m", "0"])
   end subroutine create_pillar_inputs_rotated





   subroutine create_pillar_mdu_file(mdu_file, net_file, pillar_file)
      implicit none
      character(len=*), intent(in) :: mdu_file, net_file, pillar_file

      call create_file(mdu_file, [character(len=100) :: &
                       "[model]", "Program = D-Flow FM", "FileVersion = 1.09", &
                       "[geometry]", "NetFile = "//trim(net_file), "PillarFile = "//trim(pillar_file), &
                       "PillarType = FlowNodeToFlowLink", &
                       "Bedlevuni = -5", "BedlevType = 1", "WaterLevIni = 0", "Conveyance2D = 0", "Nonlin2D = 0", &
                       "UseCaching = 0", &
                       "[numerics]", "CFLMax = 0.7", "PillarFarFieldVelocity = 0", &
                       "[physics]", "uniformFrictionCoefficient2D = 100", "uniformFrictionType = 0", &
                       "[time]", "RefDate = 20000101", "Tunit = S", "TStart = 0", "TStop = 3600", &
                       "DtUser = 1", "DtMax = 1", "DtInit = 1", &
                       "[external forcing]", "ExtForceFileNew = pillar.ext", &
                       "[output]", "MapInterval = 4000", "HisInterval = 0", "RstInterval = 0"])
   end subroutine create_pillar_mdu_file

   subroutine create_pillar_network(filename, swirl_angle)
      use m_mathconstants, only: PI_HP
      use precision, only: dp

      implicit none

      character(len=*), intent(in) :: filename
      real(kind=dp), intent(in) :: swirl_angle
      integer, parameter :: nx = 10
      integer, parameter :: ny = 10
      real(kind=dp), parameter :: L = 50.0_dp
      real(kind=dp), parameter :: B = 50.0_dp

      integer, parameter :: node_count = (nx + 1) * (ny + 1)
      integer, parameter :: edge_count = nx * (ny + 1) + (nx + 1) * ny
      integer, parameter :: face_count = nx * ny
      integer, dimension(2, edge_count) :: edge_nodes
      integer, dimension(4, face_count) :: face_nodes
      real(kind=dp), dimension(node_count) :: x, y
      integer :: i, j, node, edge, face, bottom_left
      real(kind=dp) :: dx
      real(kind=dp) :: dy
      real(kind=dp) :: angle_ds
      real(kind=dp) :: ds

      dx = L / real(nx, dp)
      dy = B / real(ny, dp)

      node = 0
      do j = 0, ny
         do i = 0, nx
            node = node + 1
            x(node) = dx * real(i, dp)
            y(node) = dy * real(j, dp)
         end do
      end do
      
      ! translate to centre around (0, 0)
      do node = 1, node_count
         x(node) = x(node) - L / 2.0_dp
         y(node) = y(node) - B / 2.0_dp
      end do

      ! rotate the mesh by the swirl angle
      do node = 1, node_count
         ds = sqrt(x(node)**2 + y(node)**2)
         angle_ds = (swirl_angle * PI_HP / 180.0_dp) * exp(-((ds/15.0_dp)**4.0_dp))
         !write(*,*) "Node:", node, "ds:", ds, "angle_ds:", angle_ds * 180.0_dp / PI_HP
         x(node) = x(node) * cos(angle_ds) - y(node) * sin(angle_ds)
         y(node) = x(node) * sin(angle_ds) + y(node) * cos(angle_ds)
      end do

      ! translate back to centre around (L/2, B/2)
      do node = 1, node_count
         x(node) = x(node) + L / 2.0_dp
         y(node) = y(node) + B / 2.0_dp
      end do

      ! create edge connectivity for the mesh
      edge = 0
      do j = 0, ny
         do i = 0, nx - 1
            edge = edge + 1
            edge_nodes(:, edge) = [j * (nx + 1) + i + 1, j * (nx + 1) + i + 2]
         end do
      end do
      do j = 0, ny - 1
         do i = 0, nx
            edge = edge + 1
            edge_nodes(:, edge) = [j * (nx + 1) + i + 1, (j + 1) * (nx + 1) + i + 1]
         end do
      end do

      face = 0
      do j = 0, ny - 1
         do i = 0, nx - 1
            face = face + 1
            bottom_left = j * (nx + 1) + i + 1
            face_nodes(:, face) = [bottom_left, bottom_left + 1, bottom_left + nx + 2, bottom_left + nx + 1]
         end do
      end do

      call write_pillar_network(filename, x, y, edge_nodes, face_nodes)
   end subroutine create_pillar_network

   subroutine create_rotated_pillar_network(filename)
      use netcdf, only: nf90_fill_int

      character(len=*), intent(in) :: filename
      integer, parameter :: n = 6! Even so all four corners are mesh nodes.
      integer, parameter :: max_faces = n * (n + 2) / 2
      integer, parameter :: max_nodes = max_faces + 1 + 2 * (n / 2 + 1)
      integer, parameter :: max_edges = 2 * max_faces
      real(kind=dp), parameter :: spacing = 50.0_dp / real(n, dp)
      integer, dimension(4), parameter :: di = [-1, 0, 1, 0], dj = [0, -1, 0, 1]
      integer, dimension(0:n, 0:n) :: node_at
      integer, dimension(5, max_faces) :: face_nodes
      integer, dimension(2, 4 * max_faces) :: edge_nodes
      integer, dimension(0:n / 2) :: left_boundary_nodes, right_boundary_nodes
      real(kind=dp), dimension(max_nodes) :: x, y
      integer :: i, j, k, ii, jj, node, face, edge, vertex_count, a, b, lo, hi

      node = 0
      do j = 0, n
         do i = mod(j, 2), n, 2
            node = node + 1
            node_at(i, j) = node
            x(node) = spacing * real(i, dp)
            y(node) = spacing * real(j, dp)
         end do
      end do

      do j = 0, n, 2
         node = node + 1
         left_boundary_nodes(j / 2) = node
         x(node) = -5.0_dp
         y(node) = spacing * real(j, dp)

         node = node + 1
         right_boundary_nodes(j / 2) = node
         x(node) = 55.0_dp
         y(node) = spacing * real(j, dp)
      end do

      face = 0
      edge = 0
      face_nodes = nf90_fill_int
      do j = 0, n
         do i = 1 - mod(j, 2), n, 2
            face = face + 1
            vertex_count = 0
            ! At a boundary, omitting the outside tip leaves a right triangle.
            do k = 1, 4
               ii = i + di(k)
               jj = j + dj(k)
               if (ii < 0 .or. ii > n .or. jj < 0 .or. jj > n) then
                  cycle
               end if
               vertex_count = vertex_count + 1
               face_nodes(vertex_count, face) = node_at(ii, jj)
            end do

            if (mod(j, 2) == 1 .and. (i == 0 .or. i == n)) then
               vertex_count = 5
               if (i == 0) then
                  face_nodes(4:5, face) = [left_boundary_nodes((j + 1) / 2), left_boundary_nodes((j - 1) / 2)]
               else
                  face_nodes(5, face) = face_nodes(3, face)
                  face_nodes(3:4, face) = [right_boundary_nodes((j - 1) / 2), right_boundary_nodes((j + 1) / 2)]
               end if
            end if

            do k = 1, vertex_count
               a = face_nodes(k, face)
               b = face_nodes(mod(k, vertex_count) + 1, face)
               lo = min(a, b)
               hi = max(a, b)
               if (.not. any(edge_nodes(1, :edge) == lo .and. edge_nodes(2, :edge) == hi)) then
                  edge = edge + 1
                  edge_nodes(:, edge) = [lo, hi]
               end if
            end do
         end do
      end do

      call write_pillar_network(filename, x(:node), y(:node), edge_nodes(:, :edge), face_nodes(:, :face))
   end subroutine create_rotated_pillar_network

   subroutine write_pillar_network(filename, x, y, edge_nodes, face_nodes)
      use netcdf

      character(len=*), intent(in) :: filename
      real(kind=dp), dimension(:), intent(in) :: x, y
      integer, dimension(:, :), intent(in) :: edge_nodes, face_nodes
      integer :: ncid, node_dim, edge_dim, face_dim, max_face_nodes_dim, two_dim
      integer :: mesh_var, x_var, y_var, edge_nodes_var, face_nodes_var

      call check_netcdf(nf90_create(filename, NF90_CLOBBER, ncid))
      call check_netcdf(nf90_put_att(ncid, NF90_GLOBAL, "Conventions", "CF-1.8 UGRID-1.0"))
      call check_netcdf(nf90_def_dim(ncid, "mesh2d_nNodes", size(x), node_dim))
      call check_netcdf(nf90_def_dim(ncid, "mesh2d_nEdges", size(edge_nodes, 2), edge_dim))
      call check_netcdf(nf90_def_dim(ncid, "mesh2d_nFaces", size(face_nodes, 2), face_dim))
      call check_netcdf(nf90_def_dim(ncid, "mesh2d_nMax_face_nodes", size(face_nodes, 1), max_face_nodes_dim))
      call check_netcdf(nf90_def_dim(ncid, "Two", 2, two_dim))

      call check_netcdf(nf90_def_var(ncid, "mesh2d", NF90_INT, mesh_var))
      call check_netcdf(nf90_put_att(ncid, mesh_var, "cf_role", "mesh_topology"))
      call check_netcdf(nf90_put_att(ncid, mesh_var, "topology_dimension", 2))
      call check_netcdf(nf90_put_att(ncid, mesh_var, "node_coordinates", "mesh2d_node_x mesh2d_node_y"))
      call check_netcdf(nf90_put_att(ncid, mesh_var, "edge_node_connectivity", "mesh2d_edge_nodes"))
      call check_netcdf(nf90_put_att(ncid, mesh_var, "face_node_connectivity", "mesh2d_face_nodes"))

      call check_netcdf(nf90_def_var(ncid, "mesh2d_node_x", NF90_DOUBLE, [node_dim], x_var))
      call check_netcdf(nf90_def_var(ncid, "mesh2d_node_y", NF90_DOUBLE, [node_dim], y_var))
      call check_netcdf(nf90_def_var(ncid, "mesh2d_edge_nodes", NF90_INT, [two_dim, edge_dim], edge_nodes_var))
      call check_netcdf(nf90_put_att(ncid, edge_nodes_var, "cf_role", "edge_node_connectivity"))
      call check_netcdf(nf90_put_att(ncid, edge_nodes_var, "start_index", 1))
      call check_netcdf(nf90_def_var(ncid, "mesh2d_face_nodes", NF90_INT, [max_face_nodes_dim, face_dim], face_nodes_var))
      call check_netcdf(nf90_put_att(ncid, face_nodes_var, "cf_role", "face_node_connectivity"))
      call check_netcdf(nf90_put_att(ncid, face_nodes_var, "start_index", 1))
      call check_netcdf(nf90_put_att(ncid, face_nodes_var, "_FillValue", NF90_FILL_INT))

      call check_netcdf(nf90_enddef(ncid))
      call check_netcdf(nf90_put_var(ncid, x_var, x))
      call check_netcdf(nf90_put_var(ncid, y_var, y))
      call check_netcdf(nf90_put_var(ncid, edge_nodes_var, edge_nodes))
      call check_netcdf(nf90_put_var(ncid, face_nodes_var, face_nodes))
      call check_netcdf(nf90_close(ncid))
   end subroutine write_pillar_network

   subroutine check_netcdf(status)
      use netcdf, only: nf90_noerr, nf90_strerror

      integer, intent(in) :: status

      if (status /= nf90_noerr) then
         error stop nf90_strerror(status)
      end if
   end subroutine check_netcdf

end module test_pillar
