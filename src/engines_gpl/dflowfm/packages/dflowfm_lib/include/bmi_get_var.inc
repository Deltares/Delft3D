!----- AGPL --------------------------------------------------------------------
!                                                                               
!  Copyright (C)  Stichting Deltares, 2015-2026.                                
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

  select case(var_name)
  case("DFM_COMM_DFMWORLD") !< [-] The MPI communicator for dflowfm (FORTRAN handle). {"rank": 0}
     x = c_loc(DFM_COMM_DFMWORLD)
  case("iglobal_s") !< [-] global flow node numbers to help output aggregation later. Should exactly correspond with the original unpartitioned flow node numbers! (as opposed to iglobal) {"shape": ["ndx"]}
     x = c_loc(iglobal_s)
  case("hwav") !< [m] FM-derived root mean square wave height, {"location": "face", "shape": ["ndx"]}
     x = c_loc(hwav)
  case("twav") !< [s] FM-derived wave period {"location": "face", "shape": ["ndx"]}
     x = c_loc(twav)
  case("twavcom") !< [s] raw wave period from external source {"location": "face", "shape": ["ndx"]}
     x = c_loc(twavcom)
  case("uorb") !< [m/s] orbital velocity {"location": "face", "shape": ["ndx"]}
     x = c_loc(uorb)
  case("bodsed") !< [kg m-2] Available sediment in the bed in flow cell center. {"location": "face", "shape": ["stmpar%morlyr%settings%nfrac", "ndx"], "internal": "stmpar%morlyr%state%bodsed"}
     x = c_loc(stmpar%morlyr%state%bodsed)
  case("dpsed") !< [m] Sediment thickness in the bed in flow cell center. {"location": "face", "shape": ["ndx"], "internal": "stmpar%morlyr%state%dpsed"}
     x = c_loc(stmpar%morlyr%state%dpsed)
  case("msed") !< [kg m-2] Available sediment in a layer of the bed in flow cell center. {"location": "face", "shape": ["stmpar%morlyr%settings%nfrac", "stmpar%morlyr%settings%nlyr", "ndx"], "internal": "stmpar%morlyr%state%msed"}
     x = c_loc(stmpar%morlyr%state%msed)
  case("thlyr") !< [m] Thickness of a layer of the bed in flow cell center. {"location": "face", "shape": ["stmpar%morlyr%settings%nlyr","ndx"], "internal": "stmpar%morlyr%state%thlyr"}
     x = c_loc(stmpar%morlyr%state%thlyr)
  case("rsedeq") !< [kg m-3] Equilibrium sediment concentration. {"location": "face", "shape": ["ndx","stmpar%lsedsus"], "internal": "sedtra%rsedeq"}
     x = c_loc(sedtra%rsedeq)
  case("sbcx") !< [kg s-1 m-1] bed load transport due to currents, x-component. {"location": "face", "shape": ["ndx","stmpar%lsedtot"], "internal": "sedtra%sbcx"}
     x = c_loc(sedtra%sbcx)
  case("sbcy") !< [kg s-1 m-1] bed load transport due to currents, y-component. {"location": "face", "shape": ["ndx","stmpar%lsedtot"], "internal": "sedtra%sbcy"}
     x = c_loc(sedtra%sbcy)
  case("sbwx") !< [kg s-1 m-1] bed load transport due to waves, x-component. {"location": "face", "shape": ["ndx","stmpar%lsedtot"], "internal": "sedtra%sbwx"}
     x = c_loc(sedtra%sbwx)
  case("sbwy") !< [kg s-1 m-1] bed load transport due to waves, y-component. {"location": "face", "shape": ["ndx","stmpar%lsedtot"], "internal": "sedtra%sbwy"}
     x = c_loc(sedtra%sbwy)
  case("sscx") !< [kg s-1 m-1] suspended load transport due to currents, x-component. {"location": "face", "shape": ["ndx","stmpar%lsedsus"], "internal": "sedtra%sscx"}
     x = c_loc(sedtra%sscx)
  case("sscy") !< [kg s-1 m-1] suspended load transport due to currents, y-component. {"location": "face", "shape": ["ndx","stmpar%lsedsus"], "internal": "sedtra%sscy"}
     x = c_loc(sedtra%sscy)
  case("sswx") !< [kg s-1 m-1] suspended load transport due to waves, x-component. {"location": "face", "shape": ["ndx","stmpar%lsedsus"], "internal": "sedtra%sswx"}
     x = c_loc(sedtra%sswx)
  case("sswy") !< [kg s-1 m-1] suspended load transport due to waves, y-component. {"location": "face", "shape": ["ndx","stmpar%lsedsus"], "internal": "sedtra%sswy"}
     x = c_loc(sedtra%sswy)
  case("taucr") !< [kg s-2 m-1] dimensional critical shear stress taucr. {"location": "face", "shape": ["stmpar%lsedtot"], "internal": "stmpar%sedpar%taucr"}
     x = c_loc(stmpar%sedpar%taucr)
  case("tetacr") !< [-] dimensionless critical shear stress tetacr. {"location": "face", "shape": ["stmpar%lsedtot"], "internal": "stmpar%sedpar%tetacr"}
     x = c_loc(stmpar%sedpar%tetacr)
  case("InterceptThickness") !< [m] Interception layer thickness (max depth) {"location": "face", "shape": ["ndx"]}
     x = c_loc(InterceptThickness)
  case("InterceptHs") !< [m] Interception layer water depth at current time {"location": "face", "shape": ["ndx"]}
     x = c_loc(InterceptHs)
  case("PotEvap") !< [m/s] Potential evaporation {"location": "face", "shape": ["ndx"]}
     x = c_loc(PotEvap)
  case("ActEvap") !< [m/s] Actual evaporation {"location": "face", "shape": ["ndx"]}
     x = c_loc(ActEvap)
  case("infilt") !< [m3 s-1] Actual infiltration flux at current time {"location": "face", "shape": ["ndx"]}
     x = c_loc(infilt)
  case("infiltcap") !< [m s-1] Maximum infiltration capacity on each cell {"location": "face", "shape": ["ndx"]}
     x = c_loc(infiltcap)
  case("horton_state") !< [-] Infiltration capacity state (one of HORTON_CAPSTAT_(NOCHANGE|RECOVERY|INCREASE)) {"location": "face", "shape": ["ndx"]}
     x = c_loc(horton_state)
  case("shx") !< [m] current position {"shape": ["nshiptxy"]}
     x = c_loc(shx)
  case("shy") !< [m] current position {"shape": ["nshiptxy"]}
     x = c_loc(shy)
  case("shi") !< [m] current position {"shape": ["nshiptxy"]}
     x = c_loc(shi)
  case("zsp") !< [m] ship depth at flownodes {"shape": ["ndx"]}
     x = c_loc(zsp)
  case("zsp0") !< [m] ship depth at flownodes prev step {"shape": ["ndx"]}
     x = c_loc(zsp0)
  case("zspc") !< [m] ship depth at netnodes {"shape": ["numk"]}
     x = c_loc(zspc)
  case("zspc0") !< [m] ship depth at netnodes {"shape": ["numk"]}
     x = c_loc(zspc0)
  case("v0ship") !< [m] ship 0 volume {"shape": ["ndx"]}
     x = c_loc(v0ship)
  case("v1ship") !< [m] ship 1 volume {"shape": ["ndx"]}
     x = c_loc(v1ship)
  case("qinship") !< [m] ship flux (v1-v0)/dt {"shape": ["ndx"]}
     x = c_loc(qinship)
  case("vicushp") !< [m] eddyvisc ship {"shape": ["lnx"]}
     x = c_loc(vicushp)
  case("shL") !< [m] ship size L/2, B/2, D  ! for now, fixed max nr =2 {"shape": [2]}
     x = c_loc(shL)
  case("shB") !< [m] ship size L/2, B/2, D  ! for now, fixed max nr =2 {"shape": [2]}
     x = c_loc(shB)
  case("shd") !< [m] ship size L/2, B/2, D  ! for now, fixed max nr =2 {"shape": [2]}
     x = c_loc(shd)
  case("stuw") !< [N] actual thrust force in ship dir {"shape": [2]}
     x = c_loc(stuw)
  case("fstuw") !< [-] thrust setting 0-1 {"shape": [2]}
     x = c_loc(fstuw)
  case("stuwmx") !< [N] max thrust {"shape": [2]}
     x = c_loc(stuwmx)
  case("roer") !< [degree] actual rudder angle {"shape": [2]}
     x = c_loc(roer)
  case("froer") !< [degree] actual rudder setting 0-1 {"shape": [2]}
     x = c_loc(froer)
  case("roermx") !< [degree] max rudder angle {"shape": [2]}
     x = c_loc(roermx)
  case("wx") !< [m/s] wind x velocity   (m/s) at u point {"location": "edge", "shape": ["lnx"]}
     x = c_loc(wx)
  case("wy") !< [m/s] wind y velocity   (m/s) at u point {"location": "edge", "shape": ["lnx"]}
     x = c_loc(wy)
  case("rain") !< [mm/day] rain at xz,yz {"location": "face", "shape": ["ndx"]}
     x = c_loc(rain)
  case("evap") !< [m/s] evaporation at xz,yz {"location": "face", "shape": ["ndx"]}
     x = c_loc(evap)
  case("qext") !< [m3/s] External discharge per cell {"location": "face", "shape": ["ndkx"]}
     x = c_loc(qext)
  case("qextreal") !< [m3/s] Realized external discharge per cell {"location": "face", "shape": ["ndkx"]}
     x = c_loc(qextreal)
  case("vextcum") !< [m3] Cumulative realized volume through qext {"location": "face", "shape": ["ndkx"]}
     x = c_loc(vextcum)
  case("rainuni") !< [mm/hr] uniform rain intensity. {"rank": 0}
     x = c_loc(rainuni)
  case("numlatsg") !< [-] nr of lateral discharge providers {"rank": 0}
     x = c_loc(numlatsg)
  case("qplat") !< [m3/s] Lateral discharge of provider {"shape": ["num_layers", "numlatsg"]}
     x = c_loc(qplat)
  case("qqlat") !< [m3/s] Lateral discharge at xz,yz {"location": "face", "shape": ["num_layers","nlatnd"]}
     x = c_loc(qqlat)
  case("balat") !< [m2] total area of all cells in provider numlatsg {"shape": ["numlatsg"]}
     x = c_loc(balat)
  case("qplatCum") !< [m3/s] Cumulative lateral discharge of provider {"shape": ["numlatsg"]}
     x = c_loc(qplatCum)
  case("qplatCumPre") !< [m3/s] Cumulative lateral discharge of provider at previous history output time {"shape": ["numlatsg"]}
     x = c_loc(qplatCumPre)
  case("qplatAve") !< [m3/s] Average lateral discharge of provider during the past history output interal {"shape": ["numlatsg"]}
     x = c_loc(qplatAve)
  case("qLatReal") !< [m3/s] Realized lateral discharge {"shape": ["numlatsg"]}
     x = c_loc(qLatReal)
  case("qLatRealCum") !< [m3/s] Cumulative realized lateral discharge {"shape": ["numlatsg"]}
     x = c_loc(qLatRealCum)
  case("qLatRealCumPre") !< [m3/s] Cumulative realized lateral discharge at previous history output time {"shape": ["numlatsg"]}
     x = c_loc(qLatRealCumPre)
  case("qLatRealAve") !< [m3/s] Average realized lateral discharge during the past history output interal {"shape": ["numlatsg"]}
     x = c_loc(qLatRealAve)
  case("n1latsg") !< [-] first  nlatnd point in lateral signal numlatsg {"shape": ["numlatsg"]}
     x = c_loc(n1latsg)
  case("n2latsg") !< [-] second nlatnd point in lateral signal numlatsg {"shape": ["numlatsg"]}
     x = c_loc(n2latsg)
  case("nnlat") !< [-] for each lateral node, flow node number == pointer to qplat/balat {"shape": ["nlatnd"]}
     x = c_loc(nnlat)
  case("kclat") !< [-] for each cell: 0 when not accepting lateral discharge (e.g. pipe) {"location": "face", "shape": ["ndx"]}
     x = c_loc(kclat)
  case("Qsunmap") !< [W/m2] solar radiation reaching water surface {"name": "Qsunmap", "location": "face", "shape": ["ndx"]}
     x = c_loc(Qsunmap)
  case("spatial_secchi_depth") !< [m] Space-varying Secchi depth {"location": "face", "shape": ["ndx"]}
     x = c_loc(spatial_secchi_depth)
  case("zbndz") !< [m] waterlevel boundary points function {"location": "edge", "shape": ["nbndz"]}
     x = c_loc(zbndz)
  case("zbndu") !< [m/s] velocity   boundary points function {"location": "edge", "shape": ["nbndu"]}
     x = c_loc(zbndu)
  case("zbndq") !< [m3/s] discharge  boundary points function {"location": "edge", "shape": ["nbndu"]}
     x = c_loc(zbndq)
  case("turbulent_kinetic_energy_wu_old") !< [m2/s2] Old turbulent kinetic energy (k) at horizontal flow links at layer interface. {"shape": ["lnkx"]}
     x = c_loc(turbulent_kinetic_energy_wu_old)
  case("turbulent_kinetic_energy_wu") !< [m2/s2] Turbulent kinetic energy at layer interface u {"location": "edge", "shape": ["lnkx"], "type": "double", "aliases": ["turkin1"], "writable": true}
     x = c_loc(turbulent_kinetic_energy_wu)
  case("turkin1") !< [m2/s2] Turbulent kinetic energy at layer interface u {"location": "edge", "shape": ["lnkx"], "type": "double", "aliases": ["turkin1"], "writable": true}
     x = c_loc(turbulent_kinetic_energy_wu)
  case("turbulent_kinetic_energy_dissipation_rate_wu_old") !< [m2/s3] Old turbulent kinetic energy dissipation rate (epsilon) at horizontal flow links at layer interface. {"shape": ["lnkx"]}
     x = c_loc(turbulent_kinetic_energy_dissipation_rate_wu_old)
  case("turbulent_kinetic_energy_dissipation_rate_wu") !< [m2/s3] Turbulent kinetic energy dissipation rate (epsilon) at horizontal flow links at layer interface. {"shape": ["lnkx"]}
     x = c_loc(turbulent_kinetic_energy_dissipation_rate_wu)
  case("turbulent_kinetic_energy_ws_old") !< [m2/s2] Old turbulent kinetic energy (k) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(turbulent_kinetic_energy_ws_old)
  case("turbulent_kinetic_energy_ws") !< [m2/s2] Turbulent kinetic energy (k) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(turbulent_kinetic_energy_ws)
  case("turbulent_kinetic_energy_dissipation_rate_ws_old") !< [m2/s3] Old turbulent kinetic energy dissipation rate (epsilon) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(turbulent_kinetic_energy_dissipation_rate_ws_old)
  case("turbulent_kinetic_energy_dissipation_rate_ws") !< [m2/s3] Turbulent kinetic energy dissipation rate (epsilon) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(turbulent_kinetic_energy_dissipation_rate_ws)
  case("vicwws") !< [m2/s] turbulent vertical eddy viscosity at layer interface at s point {"location": "face", "shape": ["ndkx"]}
     x = c_loc(vicwws)
  case("vicwws_total") !< [m2/s] total vertical eddy viscosity at layer interface at s point {"location": "face", "shape": ["ndkx"]}
     x = c_loc(vicwws_total)
  case("difwws") !< [m2/s] turbulent vertical eddy diffusivity of salinity at layer interface at s point {"location": "face", "shape": ["ndkx"]}
     x = c_loc(difwws)
  case("difwws_total") !< [m2/s] total vertical eddy diffusivity of salinity at layer interface at s point {"location": "face", "shape": ["ndkx"]}
     x = c_loc(difwws_total)
  case("sum_of_discharge_times_turbulent_kinetic_energy_ws") !< [m5/s3] Sum of inflowing discharge times turbulent kinetic energy (k) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(sum_of_discharge_times_turbulent_kinetic_energy_ws)
  case("sum_of_discharge_times_turbulent_dissipation_ws") !< [m5/s4] Sum of inflowing discharge times turbulent dissipation (epsilon) at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(sum_of_discharge_times_turbulent_dissipation_ws)
  case("sum_of_inflowing_discharges_ws") !< [m3/s] Sum of inflowing discharges at vertical face center at layer interface. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(sum_of_inflowing_discharges_ws)
  case("rnveg") !< [1/m2] 3D plant density , 2D part is basis input (1/m2) {"location": "face", "shape": ["ndkx"]}
     x = c_loc(rnveg)
  case("diaveg") !< [m] 3D plant diameter, 2D part is basis input (m) {"location": "face", "shape": ["ndkx"]}
     x = c_loc(diaveg)
  case("cfuveg") !< [ ] 2D only, g/C2 in 2D such that bedstress is computed correctly {"location": "face", "shape": ["lnx"]}
     x = c_loc(cfuveg)
  case("alfaveg") !< [1/m] 2D only, stem contribution {"location": "face", "shape": ["lnx"]}
     x = c_loc(alfaveg)
  case("stemdens") !< [1/m2] TEMP 2D plant density (1/m2) {"location": "face", "shape": ["ndx"]}
     x = c_loc(stemdens)
  case("stemdiam") !< [m] TEMP 2D plant diameters (m) {"location": "face", "shape": ["ndx"]}
     x = c_loc(stemdiam)
  case("stemheight") !< [m] 2D plant heights (m) {"location": "face", "shape": ["ndx"]}
     x = c_loc(stemheight)
  case("Cdvegsp") !< [m] spatial plant Cdveg () {"location": "face", "shape": ["ndkx"]}
     x = c_loc(Cdvegsp)
  case("zws") !< [m] z-levels of interfaces (w-points) at cell centres. (s-points) (1:ndkx) {"shape": ["ndkx"]}
     x = c_loc(zws)
  case("kbot") !< [-] Layer-compressed bottom layer cell number: for each of ndx horizontal cells, we have indices to bot and top ndxk cells. {"location": "face", "shape": ["ndx"]}
     x = c_loc(kbot)
  case("ktop") !< [-] Layer-compressed top layer cell number: for each of ndx horizontal cells, we have indices to bot and top ndxk cells. {"location": "face", "shape": ["ndx"]}
     x = c_loc(ktop)
  case("Lbot") !< [-] Layer-compressed bottom layer edge number: for each of lnx horizontal links, we have indices to bot and top lnxk links. {"location": "edge", "shape": ["lnx"]}
     x = c_loc(Lbot)
  case("Ltop") !< [-] Layer-compressed top layer edge number: for each of lnx horizontal links, we have indices to bot and top lnxk links. {"location": "edge", "shape": ["lnx"]}
     x = c_loc(Ltop)
  case("laydefnr") !< [-] Pointer to laydef, if positive to unique laydef, otherwise interpolate in 1, 2, and 3. {"shape": ["lnx"]}
     x = c_loc(laydefnr)
  case("laytyp") !< [-] 1 = sigma, 2 = z. {"shape": ["mxlaydefs"]}
     x = c_loc(laytyp)
  case("laymx") !< [-] Maximum number of layers. {"shape": ["mxlaydefs"]}
     x = c_loc(laymx)
  case("nrlayn") !< [-] Maximum number of layers. {"shape": ["ndx"]}
     x = c_loc(nrlayn)
  case("nlaybn") !< [-] Bed layer number. {"shape": ["ndx"]}
     x = c_loc(nlaybn)
  case("zslay") !< [-] Z or S coordinate. {"shape": ["size(zslay, 1)", "mxlaydefs"]}
     x = c_loc(zslay)
  case("wflaynod") !< [-] Weight factors for flow nodes in indlaynod. {"shape": ["3","ndx"]}
     x = c_loc(wflaynod)
  case("indlaynod") !< [-] For each flow node: indices of nearest flownodes that have a layer definition. {"shape": ["3","ndx"]}
     x = c_loc(indlaynod)
  case("dkx") !< [-] Sigma level of interface height; only used in density controlled sigma-layers (layertype == LAYTP_DENS_SIGMA). {"shape": ["ndx"]}
     x = c_loc(dkx)
  case("sdkx") !< [-] Sum of ..; only used in density controlled sigma-layers (layertype == LAYTP_DENS_SIGMA). {"shape": ["ndx"]}
     x = c_loc(sdkx)
  case("ustb") !< [m/s] Ustar at Lbot. {"shape": ["lnx"]}
     x = c_loc(ustb)
  case("ustw") !< [m/s] Ustar at Ltop. {"shape": ["lnx"]}
     x = c_loc(ustw)
  case("ustbc") !< [m/s] Ustar at bed at netnodes. {"shape": ["numk"]}
     x = c_loc(ustbc)
  case("s0") !< [m] Waterlevel at start of timestep. {"location": "face", "shape": ["ndx"]}
     x = c_loc(s0)
  case("s1") !< [m] Waterlevel at end of timestep. {"location": "face", "shape": ["ndx"]}
     x = c_loc(s1)
  case("s1max") !< [m] Maximum waterlevel at end of timestep for Fourier output. {"location": "face", "shape": ["ndx"]}
     x = c_loc(s1max)
  case("a0") !< [m2] Storage area at start of timestep. {"location": "face", "shape": ["ndx"]}
     x = c_loc(a0)
  case("a1") !< [m2] Storage area at end of timestep. {"location": "face", "shape": ["ndx"]}
     x = c_loc(a1)
  case("vol1") !< [m3] total volume at end of timestep; in 2D models ndkx=ndx. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(vol1)
  case("vol0") !< [m3] total volume at start of timestep; in 2D models ndkx=ndx. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(vol0)
  case("vol1_f") !< [m3] Flow volume at end of timestep; in 2D models ndkx=ndx. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(vol1_f)
  case("vol0_f") !< [m3] flow volume volume at end of timestep; in 2D models ndkx=ndx. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(vol0_f)
  case("hs") !< [m] Waterdepth at cell centre = s1 - bl. {"location": "face", "shape": ["ndx"]}
     x = c_loc(hs)
  case("ucx") !< [m/s] Cell center velocity, global x-dir. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(ucx)
  case("ucy") !< [m/s] Cell center velocity, global y-dir. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(ucy)
  case("ucz") !< [m/s] Cell center velocity, global z-dir. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(ucz)
  case("ucmag") !< [m/s] Cell center velocity magnitude. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(ucmag)
  case("ucx_mor") !< [m/s] Cell center velocity for sedmor, global x-dir. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(ucx_mor)
  case("ucy_mor") !< [m/s] Cell center velocity for sedmor, global y-dir. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(ucy_mor)
  case("sa1") !< [1e-3] Salinity at end of timestep. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(sa1)
  case("satop") !< [1e-3] Salinity help in initialise, deallocated. {"location": "face", "shape": ["ndx"]}
     x = c_loc(satop)
  case("sabot") !< [1e-3] Salinity help in initialise, deallocated. {"location": "face", "shape": ["ndx"]}
     x = c_loc(sabot)
  case("tem1") !< [degC] water temperature at end of timestep. {"location": "face", "shape": ["ndkx"]}
     x = c_loc(tem1)
  case("u1") !< [m/s] Flow velocity at end of timestep. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(u1)
  case("u_to_umain") !< [-] Factor for translating general velocity to the flow velocity in the main channel at end of timestep. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(u_to_umain)
  case("q1") !< [m3/s] Discharge at end of timestep n, used as q0 in timestep n+1, statement q0 = q1 is out of code, saves 1 array. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(q1)
  case("q1_main") !< [m3/s] Discharge in main channel at end of timestep. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(q1_main)
  case("q1_floodplain1") !< [m3/s] Discharge in first floodplain, computed with q1_main. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(q1_floodplain1)
  case("q1_floodplain2") !< [m3/s] Discharge in second floodplain, computed with q1_main. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(q1_floodplain2)
  case("map_fixed_weir_energy_loss") !< [m2/s2] Fixed weir energy loss at end of timestep. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(map_fixed_weir_energy_loss)
  case("au") !< [m2] Flow area at u point. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(au)
  case("au_main") !< [m2] Main channel flow area from cross-section geometry. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(au_main)
  case("au_floodplain1") !< [m2] First floodplain flow area from cross-section geometry. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(au_floodplain1)
  case("au_floodplain2") !< [m2] Second floodplain flow area from cross-section geometry. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(au_floodplain2)
  case("hydraulic_radius") !< [m] Total 1D flow area divided by wet perimeter; missing where a wet profile has no perimeter. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(hydraulic_radius)
  case("hydraulic_radius_main") !< [m] Main channel flow area divided by its wet perimeter. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(hydraulic_radius_main)
  case("hydraulic_radius_floodplain1") !< [m] First floodplain flow area divided by its wet perimeter. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(hydraulic_radius_floodplain1)
  case("hydraulic_radius_floodplain2") !< [m] Second floodplain flow area divided by its wet perimeter. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(hydraulic_radius_floodplain2)
  case("flow_width") !< [m] Total 1D water-surface flow width from profile geometry, not maximum width wu. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(flow_width)
  case("flow_width_main") !< [m] Main channel water-surface flow width. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(flow_width_main)
  case("flow_width_floodplain1") !< [m] First floodplain water-surface flow width. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(flow_width_floodplain1)
  case("flow_width_floodplain2") !< [m] Second floodplain water-surface flow width. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(flow_width_floodplain2)
  case("au_nostrucs") !< [m2] Flow area at u point without structures. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(au_nostrucs)
  case("hu") !< [m] Upwind waterheight at u-point; for 3D layers the distance from the top of layer to the bed. {"location": "edge", "shape": ["lnx"]}
     x = c_loc(hu)
  case("frcu") !< [various] Friction coefficient set by initial fields; unit depends on friction type. {"location": "edge", "shape": ["lnx"]}
     x = c_loc(frcu)
  case("frcu_mor") !< [various] Friction coefficient in morphologically active region set by initial fields; unit depends on friction type. {"location": "edge", "shape": ["lnx"]}
     x = c_loc(frcu_mor)
  case("czu_main") !< [m0.5/s] Main channel Chezy value on flow links. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(czu_main)
  case("czu_floodplain1") !< [m0.5/s] First floodplain Chezy value on flow links. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(czu_floodplain1)
  case("czu_floodplain2") !< [m0.5/s] Second floodplain Chezy value on flow links. {"location": "edge", "shape": ["lnkx"]}
     x = c_loc(czu_floodplain2)
  case("dynveg") !< [-] Vegetation present or not. {"location": "edge", "shape": ["lnx"]}
     x = c_loc(dynveg)
  case("viusp") !< [m2/s] User defined spatial eddy viscosity coefficient at u point. {"location": "edge", "shape": ["lnx"]}
     x = c_loc(viusp)
  case("diusp") !< [m2/s] User defined spatial eddy diffusivity coefficient at u point. {"location": "edge", "shape": ["lnx"]}
     x = c_loc(diusp)
  case("fu") !< [1/s] Main diagonal. {"shape": ["lnx"]}
     x = c_loc(fu)
  case("ru") !< [m/s] rhs. {"shape": ["lnx"]}
     x = c_loc(ru)
  case("bb") !< [m2/s] Main diagonal. {"shape": ["ndx"]}
     x = c_loc(bb)
  case("dd") !< [m3/s] rhs. {"shape": ["ndx"]}
     x = c_loc(dd)
  case("ndxi") !< [-] Number of internal flowcells  (internal = 2D + 1D ). {"rank": 0}
     x = c_loc(ndxi)
  case("ndx1db") !< [-] Number of flow nodes incl. 1D bnds (internal 2D+1D + 1D bnd). {"rank": 0}
     x = c_loc(ndx1db)
  case("kfs") !< [-] node code flooding {"shape": ["ndx"]}
     x = c_loc(kfs)
  case("bare") !< [m2] bottom area, for rain and evaporaton {"location": "face", "shape": ["ndx"]}
     x = c_loc(bare)
  case("ba_mor") !< [m2] morphologically active bottom area, if < 0 use table in node type {"location": "face", "shape": ["ndx"]}
     x = c_loc(ba_mor)
  case("bl") !< [m] bottom level (m) (positive upward) {"location": "face", "shape": ["ndx"]}
     x = c_loc(bl)
  case("bl_min") !< [m] Minimal/deepest bottom level (m) (positive upward) {"location": "face", "shape": ["ndx"]}
     x = c_loc(bl_min)
  case("lnx1D") !< [-] nr of 1D flow links (so first 1D, next 2D, next boundaries). {"rank": 0}
     x = c_loc(lnx1D)
  case("lnxi") !< [-] nr of flow links (internal, 1D+2D    ). {"rank": 0}
     x = c_loc(lnxi)
  case("lnx1Db") !< [-] nr of flow links including 1D bnds (internal, 1D+2D, boundary: only 1D. 2D bnd behind it). {"rank": 0}
     x = c_loc(lnx1Db)
  case("lnx") !< [-] nr of flow links (internal + boundary). First we have 1D links, next 2D links, next boundary links (first 1D, then 2D). {"rank": 0}
     x = c_loc(lnx)
  case("ln") !< [-] 1D link (2,*) node   administration, 1=nd1,  2=nd2   linker en rechter celnr {"shape": [2, "lnkx"]}
     x = c_loc(ln)
  case("LLkkk") !< [-] Link Link admin (5,*) , 1=lowL 2=hihL, 3=leftk, 4= midk, 5=rightk {"shape": [5, "lnx"]}
     x = c_loc(LLkkk)
  case("lncn") !< [-] 2D link (2,*) corner administration, 1=nod1, 2=nod2  linker en rechter netnr {"shape": [2, "lnkx"]}
     x = c_loc(lncn)
  case("kcu") !< [-] link code, 1=1D link, 2=2D link, -1= bc 1D, -2=bc 2D, 3=lateral_1d2d_link, 4=longitudinal_1d2d_link, 5=street_inlet_1d2d_link, 7=roof_gutter_1d2d_link {"shape": ["lnx"]}
     x = c_loc(kcu)
  case("iadv") !< [-] type of advection for this link {"location": "edge", "shape": ["lnx"]}
     x = c_loc(iadv)
  case("dx") !< [m] link length (m) {"location": "edge", "shape": ["lnx"]}
     x = c_loc(dx)
  case("wu") !< [m] link initial width (m), if < 0 pointer to convtab {"location": "edge", "shape": ["lnx"]}
     x = c_loc(wu)
  case("wu_mor") !< [m] morphologically active width (m), if < 0 pointer to convtab {"location": "edge", "shape": ["lnx"]}
     x = c_loc(wu_mor)
  case("wu1D2D") !< [m] Custom input for 1D2D link widths. {"location": "edge", "shape": ["lnx1D"]}
     x = c_loc(wu1D2D)
  case("hh1D2D") !< [m] Custom input for 1D2D link height. {"location": "edge", "shape": ["lnx1D"]}
     x = c_loc(hh1D2D)
  case("bob") !< [m] left and right inside lowerside tube (binnenkant onderkant buis) HEIGHT values (m) (positive upward), adjusted for structures {"location": "edge", "shape": [2, "lnx"]}
     x = c_loc(bob)
  case("bob0") !< [m] left and right inside lowerside tube (binnenkant onderkant buis) HEIGHT values (m) (positive upward), NOT adjusted for structures {"location": "edge", "shape": [2, "lnx"]}
     x = c_loc(bob0)
  case("blup") !< [m] "upwind" bed level at u point, as determined by sethu() {"location": "edge", "shape": ["lnx"]}
     x = c_loc(blup)
  case("xu") !< [m] velocity point x {"location": "edge", "shape": ["lnx"]}
     x = c_loc(xu)
  case("yu") !< [m] velocity point y {"location": "edge", "shape": ["lnx"]}
     x = c_loc(yu)
  case("vort") !< [s-1] vorticity at netnodes {"shape": ["ndx"], "comment": "Currently not available, is nowhere allocated nor filled."}
     x = c_loc(vort)
  case("xzw") !< [m] centre of gravity {"shape": ["nump"]}
     x = c_loc(xzw)
  case("yzw") !< [m] centre of gravity {"shape": ["nump"]}
     x = c_loc(yzw)
  case("xk") !< [-] Net node x coordinate {"shape": ["numk"]}
     x = c_loc(xk)
  case("yk") !< [-] Net node y coordinate {"shape": ["numk"]}
     x = c_loc(yk)
  case("zk") !< [-] Net node z coordinate {"shape": ["numk"]}
     x = c_loc(zk)
  case("kn") !< [-] Net links: kn(1,:)=from-idx, kn(2,:)=to-idx, kn(3,:)=net link type (0/1/2/3/4) {"shape": [3, "numl"]}
     x = c_loc(kn)
  case("numk") !< [-] Nr. of net nodes. {"shape": []}
     x = c_loc(numk)
  case("zbnd1d2d1") !< [m] 1d2d boundary points 1d water level at new time level {"shape": ["nbnd1d2d"]}
     x = c_loc(zbnd1d2d1)
  case("zbnd1d2d0") !< [m] 1d2d boundary points 1d water level at previous time level {"shape": ["nbnd1d2d"]}
     x = c_loc(zbnd1d2d0)
  case("zcrest1d2d") !< [m] 1d2d helper array with crest levels {"shape": ["nbnd1d2d"]}
     x = c_loc(zcrest1d2d)
  case("edgenumbers1d2d") !< [m] 1d2d helper array with edge numbers {"shape": ["nbnd1d2d"]}
     x = c_loc(edgenumbers1d2d)
  case("kbnd1d2d") !< [-] 1d2d boundary points index array {"shape": ["5","nbnd1d2d"]}
     x = c_loc(kbnd1d2d)
  case("width_1d") !< [m] width 1D SOBEK channel --2D FM coupling {"shape": ["nbnd1d2d"]}
     x = c_loc(width_1d)
  case("qzeta_1d2d") !< [m3 s-1] 1d2d output array via BMI for qzeta in 1D SOBEK--2D FM coupling {"shape": ["nbnd1d2d"]}
     x = c_loc(qzeta_1d2d)
  case("qlat_1d2d") !< [m3 s-1] 1d2d output array via BMI for qlat in 1D SOBEK--2D FM coupling {"shape": ["nbnd1d2d"]}
     x = c_loc(qlat_1d2d)
  case("qtotal_1d2d") !< [m3 s-1] 1d2d output array via BMI for qlat in 1D SOBEK--2D FM coupling {"shape": ["nbnd1d2d"]}
     x = c_loc(qtotal_1d2d)
  case("is_sumvalsnd") !< [-] Integral values on flow nodes. {"location": "face", "shape": ["is_numndvals", "ndx"]}
     x = c_loc(is_sumvalsnd)
  case("is_maxvalsnd") !< [-] Integral values on flow nodes. {"location": "face", "shape": ["is_numndvals", "ndx"]}
     x = c_loc(is_maxvalsnd)
  case("is_dtint") !< [s] total time interval since last statistics reset. {"rank": 0}
     x = c_loc(is_dtint)
  case("ndx2d") !< [-] Number of 2D flow cells (= NUMP). {"rank": 0}
     x = c_loc(ndx2d)
  case("ndx") !< [-] Number of flow nodes (internal + boundary). {"rank": 0}
     x = c_loc(ndx)
  case("xz") !< [m/degrees_east] waterlevel point / cell centre, x-coordinate (m) {"location": "face", "shape": ["ndx"]}
     x = c_loc(xz)
  case("yz") !< [m/degrees_north] waterlevel point / cell centre, y-coordinate (m) {"location": "face", "shape": ["ndx"]}
     x = c_loc(yz)
  case("ba") !< [m2] bottom area, if < 0 use table in node type {"location": "face", "shape": ["ndx"]}
     x = c_loc(ba)
  case("ndx1d") !< [-] volume table size {"rank": 0}
     x = c_loc(ndx1d)
  end select

