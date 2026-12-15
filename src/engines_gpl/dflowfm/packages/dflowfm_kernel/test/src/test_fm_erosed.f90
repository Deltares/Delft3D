module test_fm_erosed
   use assertions_gtest
   use iso_c_utils, only: cstr
   use m_file_helpers, only: create_file
   use m_netcdf_helpers, only: create_netcdf_from_cdl

   implicit none(type, external)

contains
   !> Create a minimal UGRID mesh with four cells in a row.
   subroutine create_minimal_netfile(filename, success)
      character(len=*), intent(in) :: filename
      logical, intent(out) :: success

      call create_netcdf_from_cdl( &
         filename, &
         [character(len=80) :: &
            'netcdf minimal_net {', &
            'dimensions:', &
            '    mesh2d_nNodes = 10 ;', &
            '    mesh2d_nEdges = 13 ;', &
            '    mesh2d_nFaces = 4 ;', &
            '    mesh2d_nMax_face_nodes = 4 ;', &
            '    Two = 2 ;', &
            'variables:', &
            '    int mesh2d ;', &
            '        mesh2d:cf_role = "mesh_topology" ;', &
            '        mesh2d:topology_dimension = 2 ;', &
            '        mesh2d:node_coordinates = "mesh2d_node_x mesh2d_node_y" ;', &
            '        mesh2d:edge_node_connectivity = "mesh2d_edge_nodes" ;', &
            '        mesh2d:face_node_connectivity = "mesh2d_face_nodes" ;', &
            '    double mesh2d_node_x(mesh2d_nNodes) ;', &
            '        mesh2d_node_x:standard_name = "projection_x_coordinate" ;', &
            '        mesh2d_node_x:units = "m" ;', &
            '    double mesh2d_node_y(mesh2d_nNodes) ;', &
            '        mesh2d_node_y:standard_name = "projection_y_coordinate" ;', &
            '        mesh2d_node_y:units = "m" ;', &
            '    int mesh2d_edge_nodes(mesh2d_nEdges, Two) ;', &
            '        mesh2d_edge_nodes:cf_role = "edge_node_connectivity" ;', &
            '        mesh2d_edge_nodes:start_index = 1 ;', &
            '    int mesh2d_face_nodes(mesh2d_nFaces, mesh2d_nMax_face_nodes) ;', &
            '        mesh2d_face_nodes:cf_role = "face_node_connectivity" ;', &
            '        mesh2d_face_nodes:start_index = 1 ;', &
            '// global attributes:', &
            '        :Conventions = "CF-1.8 UGRID-1.0" ;', &
            'data:', &
            ' mesh2d_node_x = 0, 100, 200, 300, 400, 0, 100, 200, 300, 400 ;', &
            ' mesh2d_node_y = 0, 0, 0, 0, 0, 100, 100, 100, 100, 100 ;', &
            ' mesh2d_edge_nodes =', &
            ' 1, 2, 2, 3, 3, 4, 4, 5, 6, 7, 7, 8, 8, 9, 9, 10,', &
            ' 1, 6, 2, 7, 3, 8, 4, 9, 5, 10 ;', &
            ' mesh2d_face_nodes =', &
            ' 1, 2, 7, 6, 2, 3, 8, 7, 3, 4, 9, 8, 4, 5, 10, 9 ;', &
            '}' &
         ], success)
   end subroutine create_minimal_netfile

   subroutine create_six_cell_netfile(filename, success)
      character(len=*), intent(in) :: filename
      logical, intent(out) :: success

      call create_netcdf_from_cdl( &
         filename, &
         [character(len=80) :: &
            'netcdf minimal_six_cell_net {', &
            'dimensions:', &
            '    mesh2d_nNodes = 12 ;', &
            '    mesh2d_nEdges = 17 ;', &
            '    mesh2d_nFaces = 6 ;', &
            '    mesh2d_nMax_face_nodes = 4 ;', &
            '    Two = 2 ;', &
            'variables:', &
            '    int mesh2d ;', &
            '        mesh2d:cf_role = "mesh_topology" ;', &
            '        mesh2d:topology_dimension = 2 ;', &
            '        mesh2d:node_coordinates = "mesh2d_node_x mesh2d_node_y" ;', &
            '        mesh2d:edge_node_connectivity = "mesh2d_edge_nodes" ;', &
            '        mesh2d:face_node_connectivity = "mesh2d_face_nodes" ;', &
            '    double mesh2d_node_x(mesh2d_nNodes) ;', &
            '        mesh2d_node_x:standard_name = "projection_x_coordinate" ;', &
            '        mesh2d_node_x:units = "m" ;', &
            '    double mesh2d_node_y(mesh2d_nNodes) ;', &
            '        mesh2d_node_y:standard_name = "projection_y_coordinate" ;', &
            '        mesh2d_node_y:units = "m" ;', &
            '    int mesh2d_edge_nodes(mesh2d_nEdges, Two) ;', &
            '        mesh2d_edge_nodes:cf_role = "edge_node_connectivity" ;', &
            '        mesh2d_edge_nodes:start_index = 1 ;', &
            '    int mesh2d_face_nodes(mesh2d_nFaces, mesh2d_nMax_face_nodes) ;', &
            '        mesh2d_face_nodes:cf_role = "face_node_connectivity" ;', &
            '        mesh2d_face_nodes:start_index = 1 ;', &
            '// global attributes:', &
            '        :Conventions = "CF-1.8 UGRID-1.0" ;', &
            'data:', &
            ' mesh2d_node_x = 0, 100, 200, 300, 0, 100, 200, 300, 0, 100, 200, 300 ;', &
            ' mesh2d_node_y = 0, 0, 0, 0, 100, 100, 100, 100, 200, 200, 200, 200 ;', &
            ' mesh2d_edge_nodes =', &
            ' 1, 2, 2, 3, 3, 4, 5, 6, 6, 7, 7, 8, 9, 10, 10, 11, 11, 12,', &
            ' 1, 5, 2, 6, 3, 7, 4, 8, 5, 9, 6, 10, 7, 11, 8, 12 ;', &
            ' mesh2d_face_nodes =', &
            ' 1, 2, 6, 5, 2, 3, 7, 6, 3, 4, 8, 7,', &
            ' 5, 6, 10, 9, 6, 7, 11, 10, 7, 8, 12, 11 ;', &
            '}' &
         ], success)
   end subroutine create_six_cell_netfile

   subroutine create_minimal_sediment_files(fraction_count, net_file, model_index, mdu_file, layer_count)
      integer, intent(in) :: fraction_count
      character(len=*), intent(in) :: net_file
      integer, intent(in) :: model_index
      character(len=*), intent(out) :: mdu_file
      integer, intent(in), optional :: layer_count

      character(len=256), allocatable :: sediment_lines(:)
      character(len=256) :: morphology_lines(12)
      character(len=32) :: index_string, layer_string
      character(len=64) :: sediment_file, morphology_file
      integer :: i, line, vertical_layers

      write (index_string, '(i0)') model_index
      vertical_layers = 0
      if (present(layer_count)) vertical_layers = layer_count
      write (layer_string, '(i0)') vertical_layers
      sediment_file = "test_erosed_"//trim(index_string)//".sed"
      morphology_file = "test_erosed_"//trim(index_string)//".mor"
      mdu_file = "test_erosed_"//trim(index_string)//".mdu"

      allocate (sediment_lines(5 + 12 * fraction_count))
      sediment_lines(1:5) = [character(len=256) :: &
                             "[SedimentFileInformation]", &
                             "    FileVersion = 02.00", &
                             "", &
                             "[SedimentOverall]", &
                             "    Cref = 1600.0"]
      do i = 1, fraction_count
         line = 6 + (i - 1) * 12
         sediment_lines(line) = "[Sediment]"
         sediment_lines(line + 3) = "    RhoSol = 2650.0"
         if (i == 2) then
            sediment_lines(line + 1) = "    Name = Mud"
            sediment_lines(line + 2) = "    SedTyp = mud"
            sediment_lines(line + 4) = "    WS0 = 0.0001"
            sediment_lines(line + 5) = "    WSM = 0.0001"
            sediment_lines(line + 6) = "    TcrSed = 1000.0"
            sediment_lines(line + 7) = "    TcrEro = 0.2"
            sediment_lines(line + 8) = "    EroPar = 0.0001"
            sediment_lines(line + 9) = "    CDryB = 500.0"
            sediment_lines(line + 10) = "    IniSedThick = 0.1"
            sediment_lines(line + 11) = "    FacDSS = 1.0"
         else
            write (sediment_lines(line + 1), '("    Name = Sand",i0)') i
            sediment_lines(line + 2) = "    SedTyp = sand"
            if (i == 1) then
               sediment_lines(line + 4) = "    SedDia = 0.0002"
            else
               sediment_lines(line + 4) = "    SedDia = 0.0004"
            end if
            sediment_lines(line + 5) = "    CDryB = 1600.0"
            sediment_lines(line + 6) = "    IniSedThick = 0.1"
            sediment_lines(line + 7) = "    FacDSS = 1.0"
            sediment_lines(line + 8:line + 11) = ""
         end if
      end do
      call create_file(trim(sediment_file), sediment_lines)

      morphology_lines = [character(len=256) :: &
                          "[MorphologyFileInformation]", &
                          "    FileVersion = 02.00", &
                          "", &
                          "[Morphology]", &
                          "    MorFac = 1.0", &
                          "    MorStt = 0.0", &
                          "    Thresh = 0.0", &
                          "    BedUpd = true", &
                          "    EqmBc = false", &
                          "    DensIn = false", &
                          "    SedThr = 0.1", &
                          ""]
      call create_file(trim(morphology_file), morphology_lines)

      call create_file(trim(mdu_file), [character(len=256) :: &
                                        "[General]", &
                                        "    fileVersion = 1.09", &
                                        "    fileType = modelDef", &
                                        "    program = D-Flow FM", &
                                        "", &
                                        "[geometry]", &
                                        "    netFile = "//trim(net_file), &
                                        "    UseCaching = 0", &
                                        "    Kmx = "//trim(layer_string), &
                                        "    Layertype = 1", &
                                        "    BedLevType = 1", &
                                        "    Conveyance2D = -1", &
                                        "", &
                                        "[time]", &
                                        "    refDate = 20000101", &
                                        "    tUnit = S", &
                                        "    tStart = 0.0", &
                                        "    tStop = 100.0", &
                                        "    dtMax = 1.0", &
                                        "    dtUser = 1.0", &
                                        "    dtInit = 1.0", &
                                        "", &
                                        "[sediment]", &
                                        "    SedimentModelNr = 4", &
                                        "    SedFile = "//trim(sediment_file), &
                                        "    MorFile = "//trim(morphology_file)])
   end subroutine create_minimal_sediment_files

   subroutine setup_minimal_sediment_model(iresult, fraction_count, net_file, small_mesh, model_index, layer_count)
      use m_flow_modelinit, only: flow_modelinit
      use unstruc_model, only: loadModel, md_ident
      use dfm_error, only: DFM_GENERICERROR
      use m_inidat, only: inidat
      use Timers, only: timini, timon
      use m_partitioninfo, only: jampi
      use MessageHandling, only: SetMessageHandling
      use m_resetfullflowmodel, only: resetfullflowmodel

      integer, intent(out) :: iresult
      integer, intent(in) :: fraction_count
      character(len=*), intent(in) :: net_file
      logical, intent(in) :: small_mesh
      integer, intent(in) :: model_index
      integer, intent(in), optional :: layer_count

      character(len=256) :: mdu_local
      logical :: success

      call resetfullflowmodel()
      if (small_mesh) then
         call create_six_cell_netfile(net_file, success)
      else
         call create_minimal_netfile(net_file, success)
      end if
      if (.not. success) then
         iresult = DFM_GENERICERROR
         return
      end if
      call create_minimal_sediment_files(fraction_count, net_file, model_index, mdu_local, layer_count)

      md_ident = trim(mdu_local)
      call inidat()
      call timini()
      timon = .false.
      jampi = 0
      call SetMessageHandling(write2screen=.false.)
      call loadModel(mdu_local)
      iresult = flow_modelinit()
   end subroutine setup_minimal_sediment_model

   !$gtest
   !> Runs fm_erosed repeatedly, then reinitializes with more cells and
   !! sediment fractions so its retained workspace must be resized after reset.
   subroutine test_fm_erosed_workspace_reuse_and_resize() bind(C)
      use m_flowgeom, only: bl, ndx
      use m_flow, only: s1
      use m_fm_erosed, only: lsedtot, stm_included, tratyp
      use m_fm_fallve, only: fm_fallve
      use m_fm_erosed_sub, only: fm_erosed
      use sediment_basics_module, only: has_bedload
      use dfm_error, only: DFM_NOERR
      use precision, only: dp

      integer :: i, iresult, first_ndx

      call setup_minimal_sediment_model(iresult, 1, "test_erosed_net_1.nc", .false., 1)
      if (.not. f90_assert_eq(iresult, DFM_NOERR, cstr("one-fraction model init must succeed"))) then
         return
      end if
      call f90_expect_true(stm_included, cstr("sediment must be initialized"))
      call f90_expect_eq(lsedtot, 1, cstr("the first model must have one sediment fraction"))
      call f90_expect_true(has_bedload(tratyp(1)), cstr("the first model must use a bedload formula"))
      first_ndx = ndx

      do i = 1, 5
         s1(1:ndx) = bl(1:ndx) + 2.0_dp
         call fm_fallve()
         call fm_erosed()
      end do

      call setup_minimal_sediment_model(iresult, 2, "test_erosed_net_2.nc", .true., 2)
      if (.not. f90_assert_eq(iresult, DFM_NOERR, cstr("larger mixed-fraction model init must succeed"))) then
         return
      end if
      call f90_expect_true(stm_included, cstr("sediment must be reinitialized after reset"))
      call f90_expect_eq(lsedtot, 2, cstr("the second model must have two sediment fractions"))
      call f90_expect_true(has_bedload(tratyp(1)), cstr("the second model's first fraction must use bedload"))
      call f90_expect_true(.not. has_bedload(tratyp(2)), cstr("the second model's second fraction must use erosion"))
      call f90_expect_true(ndx > first_ndx, cstr("the second model must use a larger mesh"))

      do i = 1, 5
         s1(1:ndx) = bl(1:ndx) + 2.0_dp
         call fm_fallve()
         call fm_erosed()
      end do
   end subroutine test_fm_erosed_workspace_reuse_and_resize

   !$gtest
   !> Ensures mixed transport includes maximum-neighbour slopes for mud erosion.
   subroutine test_fm_erosed_mixed_fraction_uses_slope() bind(C)
      use m_flowgeom, only: bl, ndx, lnx
      use m_flow, only: s0, s1, taubxu
      use m_flowtimes, only: julrefdat, time1
      use m_fm_erosed, only: lsedtot, stm_included, tratyp, sourse, e_dzdn, wetslope
      use m_sediment, only: stmpar
      use m_fm_fallve, only: fm_fallve
      use m_fm_erosed_sub, only: fm_erosed
      use morphology_data_module, only: PARSOURCE_FIELD, PARSOURCE_TIME
      use sediment_basics_module, only: has_bedload
      use dfm_error, only: DFM_NOERR
      use table_handles, only: readtable, gettable, cleartable
      use precision, only: dp, fp

      integer :: i, iresult, tcrero_parameter_index, itable, ipar, npar
      character(len=256) :: error_message
      real(kind=fp) :: original_time1

      call setup_minimal_sediment_model(iresult, 2, "test_erosed_slope.nc", .false., 3)
      if (.not. f90_assert_eq(iresult, DFM_NOERR, cstr("mixed-fraction model init must succeed"))) then
         return
      end if
      call f90_expect_true(stm_included, cstr("sediment must be initialized"))
      call f90_expect_eq(lsedtot, 2, cstr("the model must have two sediment fractions"))
      call f90_expect_true(has_bedload(tratyp(1)), cstr("the first fraction must use bedload"))
      call f90_expect_true(.not. has_bedload(tratyp(2)), cstr("the mud fraction must use erosion"))
      call f90_expect_true(all(stmpar%trapar%iparfile(:, 2) == 0), cstr("mud transport parameters must be constant"))

      bl(1:ndx) = [0.0_dp, 50.0_dp, 100.0_dp, 150.0_dp]
      s0(1:ndx) = bl(1:ndx) + 2.0_dp
      s1(1:ndx) = bl(1:ndx) + 2.0_dp
      taubxu(1:lnx) = 0.16_dp
      wetslope = 0.1_fp

      call fm_fallve()
      call fm_erosed()

      call f90_expect_true(any(abs(e_dzdn(1:lnx)) > wetslope), cstr("the mesh must exceed the wet-slope threshold"))
      call f90_expect_true(all(sourse(1:ndx, 2) > 0.0_fp), cstr("slope-adjusted mud erosion must be positive in every cell"))

      tcrero_parameter_index = 0
      do i = 1, stmpar%trapar%npar
         if (trim(stmpar%trapar%parname(i, 2)) == "TcrEro") then
            tcrero_parameter_index = i + 10
            exit
         end if
      end do
      call f90_expect_true(tcrero_parameter_index > 0, cstr("the mud formula must expose TcrEro"))
      if (tcrero_parameter_index <= 0) then
         return
      end if

      if (associated(stmpar%trapar%parfile)) then
         deallocate (stmpar%trapar%parfile)
      end if
      allocate (stmpar%trapar%parfile(1))
      allocate (stmpar%trapar%parfile(1)%parfld(1:ndx))
      stmpar%trapar%parfile(1)%source = PARSOURCE_FIELD
      stmpar%trapar%parfile(1)%parfld(1:ndx) = 0.05_fp
      stmpar%trapar%parfile(1)%parfld(2:ndx:2) = 2.0_fp
      stmpar%trapar%nparfile = 1
      stmpar%trapar%iparfile(tcrero_parameter_index, 2) = 1

      call fm_erosed()

      call f90_expect_true(sourse(1, 2) > 0.0_fp, cstr("the lower spatial TcrEro must allow erosion"))
      call f90_expect_true(.not. (sourse(2, 2) > 0.0_fp), cstr("the higher spatial TcrEro must suppress erosion"))

      deallocate (stmpar%trapar%parfile(1)%parfld)
      stmpar%trapar%parfile(1)%source = PARSOURCE_TIME
      stmpar%trapar%parfile(1)%irec_ts = 1
      stmpar%trapar%parfile(1)%refjulday = julrefdat
      stmpar%trapar%parfile(1)%timhr = -1.0e10_fp
      stmpar%trapar%parfile(1)%par = -999.0_fp
      call create_file("test_erosed_tcrero.bct", [character(len=256) :: &
                                                  "table-name 'TcrEro parameters'", &
                                                  "contents 'Uniform'", &
                                                  "location 'General'", &
                                                  "time-function 'non-equidistant'", &
                                                  "reference-time 20000101", &
                                                  "time-unit 'hours'", &
                                                  "interpolation 'linear'", &
                                                  "parameter 'time' unit '[hours]'", &
                                                  "parameter 'TcrEro' unit '[N/m2]'", &
                                                  "records-in-table 2", &
                                                  "0.0 0.05", &
                                                  "1.0 2.0"])
      call readtable(stmpar%trapar%parfile(1)%ts, "test_erosed_tcrero.bct", julrefdat, error_message)
      if (error_message /= "") then
         call cleartable(stmpar%trapar%parfile(1)%ts)
         call f90_expect_true(.false., cstr(trim(error_message)))
         return
      end if
      call gettable(stmpar%trapar%parfile(1)%ts, "General", "TcrEro", itable, ipar, npar, 1, error_message)
      if (error_message /= "") then
         call cleartable(stmpar%trapar%parfile(1)%ts)
         call f90_expect_true(.false., cstr(trim(error_message)))
         return
      end if
      stmpar%trapar%parfile(1)%itable_ts = itable
      stmpar%trapar%parfile(1)%ipar_ts = ipar
      stmpar%trapar%parfile(1)%npar_ts = npar

      original_time1 = time1
      time1 = 0.0_fp
      call fm_erosed()
      call f90_expect_true(all(sourse(1:ndx, 2) > 0.0_fp), cstr("the low time-dependent TcrEro must allow erosion"))

      time1 = 3600.0_fp
      call fm_erosed()
      call f90_expect_true(.not. any(sourse(1:ndx, 2) > 0.0_fp), cstr("the high time-dependent TcrEro must suppress erosion"))
      time1 = original_time1
      call cleartable(stmpar%trapar%parfile(1)%ts)
   end subroutine test_fm_erosed_mixed_fraction_uses_slope

   !$gtest
   !> Exercises fm_erosed with vertically packed scratch and varying column depths.
   subroutine test_fm_erosed_three_dimensional_workspace_extent() bind(C)
      use m_flow, only: kbot, ktop, kmx, kmxn, ndkx, s0, s1, taubxu
      use m_flowgeom, only: bl, lnx, ndx
      use m_fm_erosed, only: lsedtot, sourse, stm_included, tratyp, wetslope
      use m_fm_fallve, only: fm_fallve
      use m_fm_erosed_sub, only: fm_erosed
      use dfm_error, only: DFM_NOERR
      use precision, only: dp, fp
      use sediment_basics_module, only: has_bedload

      integer :: iresult

      call setup_minimal_sediment_model(iresult, 2, "test_erosed_net_3d.nc", .false., 4, 3)
      if (.not. f90_assert_eq(iresult, DFM_NOERR, cstr("three-dimensional model init must succeed"))) then
         return
      end if
      call f90_expect_true(stm_included, cstr("sediment must be initialized"))
      call f90_expect_eq(lsedtot, 2, cstr("the 3D model must have two sediment fractions"))
      call f90_expect_true(has_bedload(tratyp(1)), cstr("the first fraction must use bedload"))
      call f90_expect_true(.not. has_bedload(tratyp(2)), cstr("the second fraction must use erosion"))
      call f90_expect_true(kmx > 1, cstr("the model must have multiple vertical layers"))
      call f90_expect_true(ndkx > ndx, cstr("vertical workspace extent must exceed the horizontal cell count"))
      call f90_expect_true(all(kmxn(1:ndx) == kmx), cstr("each column must contain the configured vertical layers"))
      call f90_expect_true(all(kbot(1:ndx) > 0) .and. all(ktop(1:ndx) <= ndkx), &
                           cstr("each column's vertical bounds must fit the packed extent"))
      call f90_expect_true(any(kbot(1:ndx) /= kbot(1)), cstr("bottom indices must vary across packed columns"))
      call f90_expect_true(any(ktop(1:ndx) /= ktop(1)), cstr("top indices must vary across packed columns"))

      bl(1:ndx) = [0.0_dp, 50.0_dp, 100.0_dp, 150.0_dp]
      s0(1:ndx) = bl(1:ndx) + [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp]
      s1(1:ndx) = s0(1:ndx)
      taubxu(1:lnx) = 0.16_dp
      wetslope = 0.1_fp
      call fm_fallve()
      call fm_erosed()

      call f90_expect_true(all(abs(sourse(1:ndx, 1)) <= huge(0.0_fp)), &
                           cstr("three-dimensional sediment source values must remain finite"))
      call f90_expect_true(all(sourse(1:ndx, 2) > 0.0_fp), &
                           cstr("three-dimensional sloping-bed mud erosion must be positive in every cell"))
   end subroutine test_fm_erosed_three_dimensional_workspace_extent
end module test_fm_erosed
