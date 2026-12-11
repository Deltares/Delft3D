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

module m_flowparameters
   use precision, only: dp
   use m_sediment, only: jased
   use m_missing
   use m_waveconst
   use messagehandling, only: idlen
   use m_array_or_scalar, only: t_array_or_scalar
   use string_module, only: str_tolower

   implicit none(type, external)

   integer :: itstep !< time step 0=no, 1 =step_explicit, 2=step_reduce, 3=step_jacobi, 4: explicit
   integer :: iadvec !< adv type, 0=no, 1 = Wenneker vol, qu-udzt array, 2=1, function,
   !< 3 =Perot in uit, 4 =Perot in, explicit
   !< 5 =Perot in uit, 6 =Perot in, piaczek teta
   !< 7 =Perot in uit, 8 =Perot in, piaczek fully implicit
   !< 9 =Perot in uit, 10=Perot in, piaczek fully implicit, weir + factor
   !< 11=Perot in uit, 12=Perot in, piaczek fully implicit, gate + factor
   !< 20=Energy conserving compact, piaczek fully implicit, weir
   integer :: maxNonlinearIterations !< maximal iterations in non linear iteration loop before a time step reduction is applied
   logical :: setHorizontalBobsFor1d2d !< bobs are set to 2d bedlevel, to prevent incorrect storage in sewer system.
   logical :: dxDoubleAt1DEndNodes !< indicaties whether a 1D grid cell at the end of a network has to be extended with 0.5*dx
   integer :: iadvec1D !< same, now for 1D links
   integer :: iadveccorr1D2D !< Advection correction of 1D2D link volume (0: none, 1: link volume au*dx')
   logical :: calc_bedlevel_over_inactive_links
   logical :: changeVelocityAtStructures !< Set the flow velocity at structures in setucxucyucxuucyu to the
   !< flow velocity upstream of the structure
   logical :: changeStructureDimensions !< Change the crestwidth of a structure, in case the crestwidth is larger than the
   !< wet surface width and make sure the crest level is equal or larger than the
   !< bed level of the channel.
   integer :: lincontin !< 0 = no, 1 = yes linear continuity

   integer :: Perot_type !< Perot weigthing type of cell center velocities ucx, ucy
                        !! in vectors:
                        !! 0 : uc*sum(w) = sum (u W)
                        !! 1 : uc*A      = sum(u dxa W)
                        !! 2 : uc*A*hs   = sum(u dxa W hu ), ie waterdepth dependent
   ! To do: Check unused options (UNST-8641)
   ! 2 : uc*V      = sum(q dxa      ), ie waterdepth dependent
   ! 3 : uc*A*humx = sum(u dxa W hu ), humx = max(hu)
   ! 4 : uc*A*humx = sum(u dxa W hu ), humx = max(hu)
   ! 5 : uc*Vc     = sum(u dxa W hu ), Vc = dxa W hu based volume in cell
   ! 6 : as 5, also for Coriolis
   integer, parameter :: NOT_DEFINED = -1
   integer, parameter :: PEROT_WIDTH_BASED = 0 !< uc*sum(w) = sum (u W)
   integer, parameter :: PEROT_AREA_BASED = 1 !< uc*A      = sum(u dxa W)
   integer, parameter :: PEROT_VOLUME_BASED = 2 ! uc*A*hs   = sum(u dxa W hu ), ie waterdepth dependent

   integer :: Perot_weight_update !> Perot weight update for 1D nodes (0: no (default), 1: yes)

   integer :: jacomp = 1 !! same now for netnodes, 0 = default, 1 = use cs, sn in weighting, 2=regular scalar x,y interpolation based on banf

   integer :: autotrisam = 1 !< Generate triangles after generating samplles in polygon (0:no 1:yes)

   integer :: icorio !< Coriolis weigthing

   integer :: newcorio = 1 !< 0=prior to 27-11-2019, 1=no normal forcing on open bnds, plus 12 variants

   integer :: jacorioconstant = 0 !< 0=default, 1=Coriolis constant in sferic models anyway,2=beta plane, both in cart. and spher. coor.

   real(kind=dp) :: Oceaneddyamp = 0.0_dp !< Amplitude of testcase Oceaneddy, negative = anticyclone

   real(kind=dp) :: Oceaneddyvel = 0.0_dp !< Velocity of testcase Oceaneddy, negative = anticyclone

   real(kind=dp) :: Oceaneddysizefrac = 0.05_dp !< Length scale relative to diagonal domain size

   real(kind=dp) :: Oceaneddysize = 0.0_dp !< Length scale relative to diagonal domain size

   real(kind=dp) :: Oceaneddyxoff = 0.0_dp !< relative domain size xoffset from centre

   real(kind=dp) :: Oceaneddyyoff = 0.0_dp !< relative domain size yoffset from centre

   real(kind=dp) :: Corioadamsbashfordfac = 0.5_dp !< Coriolis Adams Bashforth , 0d0 = explicit, 0.5 = AB

   real(kind=dp) :: hhtrshcor !< if > 0 safety for hu/hs in corio for now, ==0

   real(kind=dp) :: trshcorio !< below this depth coriolis force scaled down linearly to 0

   integer :: jatidep !< use tide potential forcing yes no

   integer :: jaselfal !< use self attraction and loading yes no
   integer :: jaSELFALcorrectWLwithIni !< correct water level with initial water level in SAL

   real(kind=dp) :: doodsonstart, doodsonstop, doodsoneps

   integer :: jatrt !< Trtrou = #Y# --> 1 , Trtrou = #N# --> 0  (Delft3D style input)

   integer :: jacali !< use calibration factors (0 = no, 1 = yes)

   integer :: jasal !< Include salinity set in mdf

   integer :: temperature_model !< Temperature model, use one of TEMPERATURE_MODEL_... parameters
   integer, parameter :: TEMPERATURE_MODEL_NONE = 0 !< No temperature model
   integer, parameter :: TEMPERATURE_MODEL_TRANSPORT = 1 !< Transport only (no heat flux model)
   integer, parameter :: TEMPERATURE_MODEL_EXCESS = 3 !< Excess heat flux model
   integer, parameter :: TEMPERATURE_MODEL_COMPOSITE = 5 !< Composite heat flux model

   integer :: air_sea_interaction_model !< Air-sea interaction model, use one of AIR_SEA_INTERACTION_MODEL_... parameters
   integer, parameter :: AIR_SEA_INTERACTION_MODEL_NONE = 0 !< No air-sea interaction model
   integer, parameter :: AIR_SEA_INTERACTION_MODEL_MOST = 1 !< Bulk formulae for heat and momentum fluxes based on Monin-Obukhov Similarity Theory

   integer :: atmospheric_stability_function !< Atmospheric stability function, use one of ATMOSPHERIC_STABILITY_FUNCTION_... parameters
   integer, parameter :: ATMOSPHERIC_STABILITY_FUNCTION_NONE = 0 !< No atmospheric stability function
   integer, parameter :: ATMOSPHERIC_STABILITY_FUNCTION_ECMWF = 1 !< ECMWF atmospheric stability function

   integer :: free_convection !< Switch for free convection, use one of FREE_CONVECTION_... parameters
   integer, parameter :: FREE_CONVECTION_OFF = 0 !< Free convection off
   integer, parameter :: FREE_CONVECTION_ON = 1 !< Free convection on

   integer :: salinity_dependent_evaporation_method !< Switch for methods for determining salinity_reduction_factor_saturation_humidity
   integer, parameter :: SALINITY_DEPENDENT_EVAPORATION_NONE = 0 !< salinity_reduction_factor_saturation_humidity is 1.0 (no reduction)
   integer, parameter :: SALINITY_DEPENDENT_EVAPORATION_CONSTANT = 1 !< salinity_reduction_factor_saturation_humidity is constant
   integer, parameter :: SALINITY_DEPENDENT_EVAPORATION_LINEAR = 2 !< salinity_reduction_factor_saturation_humidity is a linear function of local salinity
   type(t_array_or_scalar), target :: salinity_reduction_factor_saturation_humidity !< Salinity reduction factor for saturation humidity in bulk formulae

   integer :: rain_temperature_method !< Method for determining rain temperature, use one of RAIN_TEMPERATURE_... parameters.
   integer, parameter :: RAIN_TEMPERATURE_AIR = 1 !< Use the air temperature in rain temperature calculations.
   integer, parameter :: RAIN_TEMPERATURE_WET_BULB = 2 !< Use the wet bulb temperature in rain temperature calculations.
   logical :: rain_temperature_from_dew_point !< True if rain temperature is determined from dew point temperature

   real(kind=dp) :: sensor_height_wind_velocity !< Sensor height of prescribed wind velocity [m]
   real(kind=dp) :: sensor_height_air_temperature !< Sensor height of prescribed air temperature [m]
   real(kind=dp) :: sensor_height_humidity !< Sensor height of prescribed humidity [m]
   real(kind=dp) :: air_viscous_momentum_coeff !< Air viscous momentum coefficient [-]
   real(kind=dp) :: air_viscous_heat_coeff !< Air viscous heat coefficient [-]
   real(kind=dp) :: air_viscous_moisture_coeff !< Air viscous moisture coefficient [-]

   integer :: janudge !< temperature and salinity nudging
   integer :: jainiwithnudge !< initialize salinity and temperature with nudge variables

   integer :: itempforcingtyp !< Forcing parameter types 1,2 relative humidity, 3,4 dew point temperature, see code

   integer :: jarhoxu !< rho effects in momentum, 0=no, 1=in horizontal adv, 2=+ in vertical adv, 3 = + in pressure term

   integer :: jawave !< Include wave model nr, 0=no, 1=fetchlimited hurdle stive + swart, 3=SWAN, 4=surfbeat, 5=Const, 7=Offline Wave Coupling

   integer :: waveforcing !< Wave forcing type, 0=no, 1=based on radiation stress gradients, 2=based on total dissipation, 3=based on dissipation at free surface and water column

   logical :: flow_without_waves = .false. !< True: Do not use Wave data in the flow computations, it will only be passed through to D-WAQ

   integer :: jawavestreaming !< Switch on in D3D model: >=1 : streaming mom , >= 2 : streaming mom + turb

   integer :: jawaveStokes !< Vertical Stokes profile: 0=no, 1 = uniform, 2 = second order Stokes profile

   integer :: jawavebreakerturbulence !< Add wave-induced production terms in turbulence modelling: 0 = no, 1 = yes

   integer :: jawavedelta = WAVE_BOUNDARYLAYER_SANA !< Wave boundary layer formulation: 1=Sana 2007

   integer :: jawaveforces !< Apply wave forces to model (1, default), or not (0)

   integer :: jawaveSwartDelwaq !< communicate to Delwaq taucur + tauwave instead of taucur

   integer :: modind = 1 !< Nr of wave-current bed friction model, 9 = vanrijn, 1 = fredsoe, etc like d3d

   integer :: jaavgwavquant = 0 !< 0=no time avg'd output for jawave==4; 1=time avg'd output for jawave==4. Avg'ing period = ti_avgwav

   integer :: ihorvic !< 0=no visc, 1=do visc

   integer :: jacreep !< Include anti-creep calculation, (0=no, 1=yes)

   integer :: jasecflow !< 0: no, 1: yes

   integer :: pillar_method !< Switch for methods for computing bridge pillars
   integer, parameter :: PILLAR_NONE = 0 !< pillar_method not active
   integer, parameter :: PILLAR_DELFT3D_FLOWNODE = 1 !< pillar_method based on reduced surface area (top view)
   integer, parameter :: PILLAR_VEGETATION_BAPTIST = 2 !< pillar_method using vegetation approach of
   integer, parameter :: PILLAR_DELFT3D_FLOWLINK = 3 !< pillar_method based on reduced cross-sectional area (side view)

   integer :: jaequili !< secondary flow intensity gets calculated as equilibrium (0=no, 1=yes)

   integer :: javiusp !< if 1 spatially varying horizontal eddy viscosity

   integer :: jadiusp !< if 1 spatially varying horizontal eddy viscosity

   integer :: jaCdwusp !< if 1 spatially varying windstress coefficient

   integer :: ja_wind_speed_factor !< if 1 wind speed multiplication factor is used

   integer :: ja_solar_radiation_factor !< if 1 solar radiation multiplication factor is used

   integer :: ja_friction_coefficient_time_dependent !< spatially and time dependent friction coefficient

   integer :: jafrculin !< use linear friction yes/no

   integer :: jaFrcInternalTides2D !< use internal tides friction (1) or not (0)

   integer :: iuvfield !< intialise this velocityfield: 0 = no
                                                        !! 1:u=y**2, 2:idem, 60 deg, 3:rotation, 4=lin, 5=lin 60 deg

   integer, parameter :: istresstyp = 3 !< 1 : full stress tensor, semi  link oriented horvic2
                                        !! 2 : full stress tensor, fully link oriented dvxc = ok and fast
                                        !! 3 : 2, volume weighted
                                        !! 4 : full node oriented
                                        !! 5 : 4, volume weighted

   integer :: irov !< 0 : free slip
                   !! 1 : partial slip
                   !! 2 : no slip
                   !! 3 : glass  (mind you, in D3DFLOW 3 means free slip)

   integer :: ibedlevmode !< 1 : See BLMODE_DFM
                                                        !! 2 : See BLMODE_D3D
   integer, parameter :: BLMODE_DFM = 1 !< ibedlevmode value: Compute bed levels solely by ibedlevtyp, i.e., derived from velocity points (or direct bl tiles)
   integer, parameter :: BLMODE_D3D = 2 !< ibedlevmode value: Compute bed levels as D3D, i.e., derived from corner point depths. Currently always deepest (== DPSOPT=MAX).

   integer :: ibedlevtyp !< 1 : Bed levels at waterlevel cells (=flow nodes), like tiles xz, yz, bl , bob = max(bl left, bl right)
                         !! 2 : Bed levels at velocity points  (=flow links),            xu, yu, blu, bob = blu,    bl = lowest connected link
                         !! 3 : Bed levels at velocity points  (=flow links), using mean network levels xk, yk, zk  bl = lowest connected link
                         !! 4 : Bed levels at velocity points  (=flow links), using min  network levels xk, yk, zk  bl = lowest connected link
   integer, parameter :: BEDLEV_TYPE_WATERLEVEL = 1
   integer, parameter :: BEDLEV_TYPE_VELOCITY = 2
   integer, parameter :: BEDLEV_TYPE_MEAN = 3
   integer, parameter :: BEDLEV_TYPE_MIN = 4
   integer, parameter :: BEDLEV_TYPE_MAX = 5
   integer, parameter :: BEDLEV_TYPE_WATERLEVEL6 = 6

   integer :: ibedlevtyp1D !< 1 : same, 1D, 1 = tiles, xz(flow)=zk(net), bob(1,2) = max(zkr,zkl) , 3=mean netnode based

   integer :: izbndpos !< 0 : waterlevel boundary location as in D3DFLOW, 1=on network boundary, 2=on specified boundary polyline

   real(kind=dp) :: blmeanbelow !<  : if not dmiss, below this level the cell centre bedlevel is the mean of surrouding netnodes
   real(kind=dp) :: blminabove !<  : if not dmiss, above this level the cell centre bedlevel is the min of surrouding netnodes
   real(kind=dp) :: blmin !<  : lowest bedlevel point in model

   real(kind=dp) :: upot0 !<  : initial potential energy
   real(kind=dp) :: ukin0 !<  : initial potential energy

   integer :: jaupdbndbl !< Update bl at boundary (1 = update, 0 = no update)
   integer :: jaupdbobbl1d !< Update bl and bobs for 1d network (call to setbobs_1d only at initialization)

   integer :: nonlin !< 1 : non-linear continuity , == max(nonlin, nonlin2D) , 2 == pressurized nonlin
   integer :: nonlin1D !< 1 : non-linear continuity eq for 1D points, only for non-rectangles
   integer :: nonlin2D !< 1 : non-linear continuity eq for 2D points, only for skewed bed, i.e. jaconveyance2D >= 1

   integer :: iproftypuni !< 1 : circle, 2 : rectan, 3 = rectan R=H, negative = closed for rain and grw
   integer :: iproftypuni5 !< idem, for streetinlets
   integer :: iproftypuni7 !< idem for roofgutterpipes
   real(kind=dp) :: slotw2D !< minimum slotwidth 2D
   real(kind=dp) :: slotw1D !< minimum slotwidth 1D

   integer :: jaconveyance2D !< 1 : yes, 0 : no
   integer :: jaconveyance3D = 0 !< 1 : yes, 0 : no
   integer :: nums1it !<   : nr of non-linear continuity iterations
   integer :: nums1mit !<   : nr of non-linear continuity iterations outer loop ic nested
   integer :: isimplefixedweirs !< 1=only links stored, 0=complete crossection paths stored

   integer :: iNormalMethod !< 0: take normal in direction of flowlinks "1-2", 1: take normal perpendicular to netlinks "3-4"
   integer :: jaimplicit !< implicit momentum eqn. (1) or not (0)
   integer :: jafilter !< apply horizontal filter (1:explicit, 2:implicit) or not (0)
   integer :: filterorder !< order of filter
   integer :: jacheckmonitor !< compute and output "checkerboard" mode monitor

   real(kind=dp) :: Uniformhu !< Uniformhu for arjen's membranes
   real(kind=dp) :: bedslope !< bed inclination testcases
   real(kind=dp) :: bedslopedir = 45.0_dp !< bed inclination dir (deg)
   real(kind=dp) :: bedwidth = 100.0_dp !< width of channel
   real(kind=dp) :: bedwaveamplitude = 0.0_dp !< bed testcases
   real(kind=dp) :: bedwavelength = 0.0_dp !< bed testcases

   real(kind=dp) :: Slopedrop2D !< Apply losses for 'rain from the roof', only if local bottom slope > Slopedrop2D, only for Slopedrop2D  > 0.0
   logical :: drop1D !< Apply losses for all 1d links,
   real(kind=dp) :: drop2D !< Apply losses in 2D if downwind z below bob + 2/3 hu
   real(kind=dp) :: drop3D !< Apply losses in 3D if downwind z below bob + 2/3 hu
   real(kind=dp) :: zwsbtol = 0.0_dp !< zws(kb0) = bl - zwsbtol
   integer :: keepzlayeringatbed = 2 !< only for z, 0=thin bed layer
   !< 1= : bedlayer=zlayer
   !< 2= : 0.5*(z2+z0), z0 being floor level layer 1, z2 being ceiling layer 2
   !< 3= : 0.5*(z2+z0)
   !< 4= : max(z1,0.5*(z2+z0)), z1 being basic z-level of layer 1
   !< 5= : max(z1,0.9*z2+0.1*z0), just another smooth recipe
   integer :: ihuz = 4 !< 1= : central from bed til second or first above local bob (in sethu)
   !< 2= : all central
   !< 3= : central from bed till highest layer with equal levels
   integer :: ihuzcsig = 3 !< 1= : sig = 0.5*(Leftsig,Rightsig)                       (in sethu)
   !< 2= : sig = max (Leftsig,Rightsig)
   !< 3= : sig = min (Leftsig,Rightsig)
   !< 4= : sig = dble(LL-Lb+1) / dble(LLbc-Lb+1), uniform independent of L,R
   integer :: keepzlay1bedvol = 0 !< 1=: Correct bed volumes for keepzlayeringatbed=1
   !< 0=: default, consistent volumes transport and baroclinic terms
   real(kind=dp) :: cflmx !< max Courant nr ()
   real(kind=dp) :: teta0 !< 1.00d0   ! .52      ! uniform teta in horizontal (),
   integer :: ivariableteta !< 0=fully implicit,   1=teta constant,        2=variable teta
                                                        !! (set teta=1.0)      (set teta=0.51->0.99)   (set teta<0)
   integer :: japiaczek33 = 1 ! testing 1 2

   integer :: jacstbnd !< Delft-3D type cell-centered velocities at boundaries (ucx, ucy)
   !< or more precise: copy of inside cell vector, WITHOUT taking bnd. normal comp.
   integer :: jaLogprofatubndin !< ubnds inflow: 0=uniform U1, 1 = log U1, 2 = user-prescribed
   integer :: jaLogprofkepsbndin !< ubnds inflow: 0=uniform U1, 1 = log U1, 2 = log U1 and k-eps accordingly
   integer :: jamodelspecific = 0 !< override for above two parameters

   integer :: limtypsa !< 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC, 21=central voor stof transport
   integer :: limtypTM !< 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC, 21=central voor stof transport
   integer :: limtypsed !< 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC, 21=central voor stof transport
   integer :: limtyphu !< 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC, 21=central voor hu
   integer :: limtypmom !< 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC, 21=central voor momentum transport
   integer :: limtypw !< 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC, 21=central voor wave action transport

   integer :: ifixedweirscheme !< 0 = no, 1 = compact stencil, 2 = whole tile lifted, full subgrid weir + factor
   integer :: ifixedweirscheme1D2D !< 0 = use regular fixedweirscheme also on 1D2D links, 1 = iterative 1d2d lateral coupling on 1D2D links
   integer :: ifxedweirfrictscheme !< 0 = friction based on hu, 1 = friction based on subgrid weirfriction scheme
   integer :: jasetadjacentbobs = 0 !< also lift adjacent bobs and bl of kadecel
   real(kind=dp) :: fixedweircontraction !< flow width = flow width*fixedweircontraction
   real(kind=dp) :: fixedweirtopwidth !< , e.g. 4.00 (m)
   real(kind=dp) :: fixedweirtopfrictcoef !< if .ne. dmiss, use this friction coefficient on top width
   real(kind=dp) :: fixedweirtalud !< , e.g. 4 ( ) for 1 to 4 talud
   real(kind=dp) :: waquaweirthetaw = 0.6_dp !< , e.g. 0.6
   real(kind=dp) :: huweirregular = 0.0_dp !< For Tabellenboek and Villemonte:
   !< hu <  huweirregular : true flow area
   !< hu >= huweirregular : flow area as if no weir present
   real(kind=dp) :: sini !< uniform initial waterlevel (m),     (uniform bottom level = zkuni)
   real(kind=dp) :: waterdepthini1D !< uniform initial depth (m)
   real(kind=dp) :: uini !< uniform initial velociy    (m/s),
   real(kind=dp) :: salini !< uniform initial sal        (ppt)
   real(kind=dp) :: deltasalinity !< uniform initial sal        (ppt)
   real(kind=dp) :: Sal0abovezlev !< sal=0 above lev= zlev      (m)
   real(kind=dp) :: temini !< uniform initial temp       (degC)
   real(kind=dp) :: spirini !< uniform initial spirint    (m/s)

   real(kind=dp) :: zbnd !< for now only, uniform waterlevel on boundary
   real(kind=dp) :: zkdropstep !< Amount of bottomlevel to be added with dropland (m)
   real(kind=dp) :: sdropstep !< Amount of water to be added with dropwater (m)

   real(kind=dp), parameter :: EPS3 = 1.0e-3_dp !< min value in storage_area check
   real(kind=dp), parameter :: EPS4 = 1.0e-4_dp !< min au in poshchk
   real(kind=dp), parameter :: EPS6 = 1.0e-6_dp !<
   real(kind=dp), parameter :: EPS8 = 1.0e-8_dp !< implicit diffusion
   real(kind=dp), parameter :: EPS10 = 1.0e-10_dp !<
   real(kind=dp), parameter :: EPS20 = 1.0e-20_dp !< turbulenceTimeIntegrationFactor
   real(kind=dp) :: epshsdif = 1.0e-2_dp !< hs < epshsdif: no vertical diffusion if hs < epshsdif
   ! parameters controlling flooding/drying/solving
   integer :: testdryflood !< Flag for testing alternative drying flooding algoritm; 0 = standard, 1 =Delft3D-FLOW
   integer :: testfixedweirs !< Flag for fixed weir options; 0 = original Villemonte approach, 1 = Sieben2007
   real(kind=dp) :: epshu !< minimum waterdepth for setting hu>0
   real(kind=dp) :: epshs !< minimum waterdepth for setting cfu
   real(kind=dp) :: epsz0 !< minimum value for roughness height
   real(kind=dp) :: chkhuexpl !< only for step_explicit:  check computed flux beneath this waterdepth
   real(kind=dp) :: chkadvd !< check advection  for 'drying' below this (upwind) waterdepth
   real(kind=dp) :: chkdifd !< check diffusion, only for jatransportautotimestepdiff== 1
   real(kind=dp) :: chkwndd !< check windstress for 'drying' below this waterdepth
   real(kind=dp) :: chktempdep !< check heatfluxes for 'drying' below this waterdepth
   real(kind=dp) :: trsh_u1Lb = 0.0_dp
   integer :: jposhchk !< check for positive waterdepth; 0 = no
   !                                                    -1 = 1.0*dts, only check for dry cells and report back, restart Nested Newton, not timestep.
   !                                                     1 = 0.7*dts, just redo
   !                                                     2 = 1.0*dts, close all links
   !                                                     3 = 0.7*dts, close all links
   !                                                     4 = 1.0*dts, reduce au
   !                                                     5 = 0.7*dts, reduce au
   integer :: jsolpos !< in iterative solver force solution above bottom level
   integer :: Icgsolver !< Solver type: 1 = Sobek Guus Stelling OMP, 2 = Sobek Guus Stelling OMP (thread-safe), 4 = Sobek Guus Stelling + Saadilud, 6 = parallel/PETSc
   integer :: max_preconditioner_reuses !< Number of PETSc solves reusing a preconditioner after a rebuild; default 10, zero disables reuse.
   integer :: Noderivedtypes !< 0=use derived types in gauss and substi, 5=use simple Fortran arrays (faster)
   integer :: jacheckmatrix !< checkmatrix

   integer :: mdump ! dump file unit nr

   real(kind=dp) :: hwetbed !< for case wetbed

   integer :: javau !< vert. adv. u1   : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL

   integer :: javau3onbnd = 0 !< vert. adv. u1 bnd UpwimpL: 0=follow javau , 1 = on bnd, 2= on and near bnd

   integer :: javakeps !< vert. adv. keps : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL

   character(len=Idlen) :: vertical_advection_type !< Vertical advection type for turbulence quantities: CentralImplicit, HigherOrderUpwindExplicit
   integer, parameter :: VERTICAL_ADVECTION_CENTRAL_IMPLICIT = 4
   integer, parameter :: VERTICAL_ADVECTION_HIGHER_ORDER_UPWIND_EXPLICIT = 6
   real(kind=dp) :: theta_vertical_tracers = 0.0_dp !< theta vertical for tracers

   integer :: javasal !< vert. adv. sa1  : 4=CentraLimpL, switched to 3 for neg. strat.

   integer :: javatem !< vert. adv. tem1 : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL, switched to 3 for neg. strat.

   integer :: javased !< vert. adv. suspended sediment concentrations : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL, 5=switched to 3 for neg stratif., 6=higher-order upwind/explicit

   integer :: jaimplicitfallvelocity = 1 !< fallvelocity implicit 1=yes, 0=no

   integer :: jahazlayer !< vertical treatment of horizontal advection in z layers 1=org, 2=sigma, 3=node volumes

   integer :: jaZlayeratubybob = 0 !< 0 = BL left/right based, 1: Linkbob based

   integer :: jaZlayercenterbedvel = 1 !< In z-layer model copy lowest u-velocity to lower cell centres

   integer :: jastructurelayersactive = 0 !< 0=general structure over all layers , 1=only through open layers

   integer :: jaZerozbndinflowadvection = 0 !< set zero advection velocity on inflow at z boundaries 0=no, 1=yes

   integer :: flow_solver !< 1=stepreduce, 2=1d implicit, 3=frozen 1d/2d, 4=sequence
   character(len=28) :: md_flow_solver = 'generic1d2d3d'
   character(len=255) :: sequence_file = ' '
   integer, parameter :: FLOW_SOLVER_FM = 1
   integer, parameter :: FLOW_SOLVER_SRE = 2
   integer, parameter :: FLOW_SOLVER_FROZEN_1D2D = 3
   integer, parameter :: FLOW_SOLVER_SEQUENCE = 4
   type :: solver_period
      real(kind=dp) :: tstart
      integer :: solver = FLOW_SOLVER_FROZEN_1D2D
      character(len=255) :: restart_file = ' '
      character(len=20) :: restart_date_time = ' '
      logical :: use_restart_bedlevel = .false.
      logical :: use_restart_bedcomp = .false.
      logical :: use_restart_timestep = .false.
   end type solver_period
   type(solver_period), allocatable :: solver_sequence(:)
   integer :: solver_period_index

   integer :: jatransportautotimestepdiff = 0 ! Auto Timestep in Transport module, 0 = limitation of diffusion, but no limitation of time-step due to diffusion, 1 = no limitation of diffusion, but limitation of time step due to diffusion, 2: no limitation of diffusion and no limitation of time step due to diffusion

   integer :: implicitdiffusion2D = 0 ! Auto Timestep in Transport module, 0 = limitation of diffusion, but no limitation of time-step due to diffusion, 1 = no limitation of diffusion, but limitation of time step due to diffusion, 2: no limitation of diffusion and no limitation of time step due to diffusion

   integer :: jadiagnostictransport = 0 ! Switch for diagnostic ("frozen") transport, 0 = prognostic transport, 1 = diagnostic transport

   integer :: jaexplicitsinks = 1

   integer :: jaanalytic !< analytic solution available in black sideview => do not also show computed surface in black

   integer :: jaustarint !< 1=integral bed layer velocity,  0=velocity at half bed layer

   integer :: jaPure1D !< along 1D channels: 0 = 2D Perot momentum scheme, 1 = 1D Perot  momentum scheme using vol1_f, 2 = 1D Perot momentum scheme using vol1, 3 = 1D momentum conservation on links, 4 = 1D weighted momentum/energy conserving, 5 = energy conserving

   integer :: jaJunction1D !< at 1D junctions: 0 = 2D mom Perot, 1 = same as along the 1D channels

   real(kind=dp) :: Eddyviscositybedfacmax !< eddyviscosityatbed = min(eddyviscosityatbed, eddyviscosityatbedfacmax*eddyviscosityatbed+1 )

   real(kind=dp) :: Eddyviscositysurfacmax !< eddyviscosityatbed = min(eddyviscosityatsur, eddyviscosityatseufacmax*eddyviscosityatsur-1 )

   integer :: jaqaisq1 = 0 !< 1 : qa = q1, 0 : qa = au*u1

   integer :: inisal2D !< 1 if specified through meteo module

   integer :: initem2D !< 1 if specified through meteo module

   integer :: inised2D !< 1 if specified through meteo module

   integer :: inivel !< initial velocity (1) or not (0)

   real(kind=dp) :: cffacver = 0.0_dp !< switch to low order at high cf in constituent transport vertical, 1d0=yes, 0d0 = no

   real(kind=dp) :: cffachormom = 1.0_dp !< switch to low order at high cf in horizontal mom. transport, 1d0=yes, 0d0 = no

   real(kind=dp) :: cfexphormom = 1.0_dp !< exponent of same

   real(kind=dp) :: cfconhormom = 0.0_dp !< constant of same

   real(kind=dp) :: cffachu = 1.0_dp !< switch to low order at high cf in sethu, 1d0=yes, 0d0 = no

   real(kind=dp) :: cfexphu = 1.0_dp !< exponent of same

   real(kind=dp) :: toplayminthick !< minimum top layer thickness (m)

   real(kind=dp) :: botlayminthick !< minimum bot layer thickness (m)

   real(kind=dp) :: uniformsalinityabovez !< above this level uniform inisaltop (m) dmiss==do not use

   real(kind=dp) :: uniformsalinitybelowz !< below this level uniform inisal    (m) dmiss==do not use

   integer :: jbasqbnddownwindhs !< 0 : original hu on qbnd, 1 = downwind hs on qbnd

   integer :: max_iterations_vertical_forester_sal !< Maximum number of iterations for vertical forester filter for salinity
   integer :: max_iterations_vertical_forester_tem !< Maximum number of iterations for vertical forester filter for temperature

   real(kind=dp) :: salmax !< filter if sal > maxsal

   integer :: jaupwindsrc !< 1st-order upwind advection (1) or higher-order (0)

   integer :: jadiffusiononbnd = 1 !< 0 switches off diffusion on open boundaries
   
   integer :: jasedtrails !< sedtrails custom averaged output - 0: no (default) ; 1: yes

   integer :: jasourcesink !< 1: source+sink 2:source 3:sink for sediment

   integer :: jalogsolverconvergence !< log solver convergence message bloat - 0: no (default) ; 1: yes
   integer :: jalogtransportsolverlimiting !< log transport solver limiting message bloat - 0: no (default) ; 1: yes

   integer :: jadpuopt !< option for bed level at velocity point in case of tile approach bed level: 1 = max (default). This is equivalent to min in Delft3D 4; 2 = mean.
   integer :: jaextrapbl !< option for extrapolating bed level at boundaries according to the slope: 0 = no extrapolation (default); 1 = extrapolate. Necessary for analytical solutions.

   type :: HisWriteSettings
      integer :: bal = 1 !< Write mass balance/volume totals to his file, 0: no, 1: yes
      integer :: sourcesink = 1 !< Write discharge/volume at sources/sinks, 0: no, 1: yes
      integer :: bubblescreens = 1 !< Write bubble screen parameters to his file, 0: no, 1: yes
      integer :: tur = 1 !< Write k, eps and vicww to his file, 0: no, 1: yes
      integer :: wind = 1 !< Write wind velocities to his file, 0: no, 1: yes
      integer :: windstress = 0 !< Write wind stress to his file, 0: no, 1: yes
      integer :: bulk_exchange_coeff = 1 !< Write bulk exchange coefficients to his file, 0: no, 1: yes
      integer :: rain = 1 !< Write precipitation intensity (depth per time) to this file, 0: no, 1: yes
      integer :: infilt = 1 !< Write infiltration rate to this file, 0: no, 1: yes
      integer :: tem = 1 !< Write temperature to his file, 0: no, 1: yes
      integer :: heatflux = 1 !< Write heatfluxes to his file, 0: no, 1: yes
      integer :: sal = 1 !< Write salinity to his file, 0: no, 1: yes
      integer :: rho = 1 !< Write density  to his file, 0: no, 1: yes
      integer :: airdensity = 0 !< Write air density  to his file, 0: no, 1: yes
      integer :: watlev = 1 !< Write water level to his file, 0: no, 1: yes
      integer :: bedlev = 1 !< Write bed level to his file, 0: no, 1: yes
      integer :: watdep = 0 !< Write waterd epth to his file, 0: no, 1: yes
      integer :: velvec = 1 !< Write velocity vectors to his file, 0: no, 1: yes
      integer :: ww = 0 !< Write upward velocity to his file, 0: no, 1: yes
      integer :: sed = 1 !< Write sediment transport to his file, 0: no, 1: yes
      integer :: zcor = 1 !< Write the vertical coordinate to his file, 0: no, 1: yes
      integer :: wav = 1 !< Write wave data to his file, 0: no, 1: yes
      integer :: lateral = 1 !< Write lateral data to his file, 0: no, 1: yes
      integer :: taucurrent = 1 !< Write bed shear stress to his file, 0: no, 1: yes
      integer :: velocity = 1 !< Write velocity magnitude to his file, 0: no, 1: yes
      integer :: discharge = 1 !< Write discharge magnitude to his file, 0: no, 1: yes
      integer :: runupgauge = 1 !< Write runupgauge to his file, 0: no, 1: yes
      integer :: wqbot = 1 !< Write wqbot to his file, 0: no, 1: yes
      integer :: wqbot3d = 0 !< Write wqbot3d to his file, 0: no, 1: yes
      integer :: tracers = 1 !< Write tracers to his file, 0: no, 1: yes
      integer :: crs_flow = 1 !< Write crs_flow to his file, 0: no, 1: yes
      integer :: crs_constituents = 1 !< Write crs_constituents to his file, 0: no, 1: yes
      integer :: crs_sediment = 1 !< Write crs_sediment to his file, 0: no, 1: yes
      integer :: dred = 1 !< Write dred to his file, 0: no, 1: yes
      integer :: waq = 1 !< Write Water Quality to his file, 0: no, 1: yes

      ! His output structure keywords
      integer :: cgen = 1 !< Write structure parameters to his file, 0: n0, 1: yes
      integer :: pump = 1 !< Write pump parameters to his file, 0: n0, 1: yes
      integer :: gate = 1 !< Write gate parameters to his file, 0: n0, 1: yes
      integer :: cdam = 1 !< Write dam parameters to his file, 0: n0, 1: yes
      integer :: weir = 1 !< Write weir parameters to his file, 0: n0, 1: yes
      integer :: dambreak = 1 !< Write dambreak parameters to his file, 0: n0, 1: yes
      integer :: orifice = 1 !< Write orifice parameters to his file, 0: no, 1: yes
      integer :: bridge = 1 !< Write bridge parameters to his file, 0: no, 1: yes
      integer :: culvert = 1 !< Write culvert parameters to his file, 0: no, 1: yes
      integer :: universal_weir = 1 !< Write univeral weir parameters to his file, 0: no, 1: yes
      integer :: compound_structure = 1 !< Write compound structure parameters to his file, 0: no, 1: yes
      integer :: long_culvert = 1 !< Write long culverts parameters to his file, 0: no, 1:yes
      integer :: sigwav = 1 !< 1: sign wave height on his output; 0: hrms wave height on his output
   end type HisWriteSettings

   type :: MapWriteSettings
      integer :: s0 = 1 !< previous step water levels to map file, 0: no, 1: yes
      integer :: s1 = 1 !< water levels to map file, 0: no, 1: yes
      integer :: evap = 0 !< evaporation to map file, 0: no, 1: yes
      integer :: vol1 = 0 !< Volumes to map file, 0: no, 1: yes
      integer :: hs = 1 !< Water depths to map file, 0: no, 1: yes
      integer :: hu = 0 !< Water depths on u point to map file, 0: no, 1: yes
      integer :: anc = 0 !< Ancillary variables attribute added to map file, 0: no, 1: yes (http://cfconventions.org/cf-conventions/v1.6.0/cf-conventions.html#ancillary-data)
      integer :: au = 0 !< Total flow areas, 1D hydraulic radii and flow widths to map file, 0: no, 1: yes
      integer :: au_1d_sections = 0 !< Main channel and floodplain flow areas, hydraulic radii and flow widths to map file, 0: no, 1: yes
      integer :: u1 = 1 !< velocities to map file, 0: no, 1: yes
      integer :: u0 = 1 !< previous step velocities to map file, 0: no, 1: yes
      integer :: ucvec = 1 !< velocity vectors to map file, 0: no, 1: yes
      integer :: ucmag = 1 !< velocity vector magnitude to map file, 0: no, 1: yes
      integer :: ucqvec = 0 !< velocity vectors (discharge based) to map file, 0: no, 1: yes
      integer :: ww1 = 1 !< upward velocity on flow link to map file, 0: no, 1: yes
      integer :: numlimdt = 1 !< Write the total number of times a cell was Courant limiting to map file, 0: no, 1: yes
      integer :: taucurrent = 1 !< shear stress to map file, 0: no, 1: yes
      integer :: z0 = 0 !< roughness heights to map file, 0: no, 1: yes
      integer :: chezy_elements = 0 !< chezy roughness in flow elements to map file, 0: no, 1: yes
      integer :: chezy_links = 0 !< chezy roughness on flow links to map file, 0: no, 1: yes
      integer :: chezy_links_1d_sections = 0 !< Main channel and both floodplain Chezy values on flow links to map file, 0: no, 1: yes
      integer :: chezy_input = 0 !< chezy input roughness on flow links to map file, 0: no, 1: yes
      integer :: tem = 1 !< temperature to map file, 0: no, 1: yes
      integer :: heatflux = 0 !< heatflux to map file, 0: no, 1: yes
      integer :: sal = 1 !< salinity to map file, 0: no, 1: yes
      integer :: cali = 1 !< roughness calibration factors to map file, 0: no, 1: yes
      integer :: const = 1 !< constituents to map file, 0: no, 1: yes
      integer :: sed = 1 !< sediment fractions to map file, 0: no, 1: yes
      integer :: tur = 1 !< k, eps and vicww to map file, 0: no, 1: yes
      integer :: trachy = 1 !< trachytope roughnesses to map file, 0: no, 1: yes
      integer :: rain = 0 !< wind velocities to map file, 0: no, 1: yes
      integer :: icept = 0 !< Interception layer to map file, 0: no, 1: yes
      integer :: wind = 1 !< wind velocities to map file, 0: no, 1: yes
      integer :: windstress = 0 !< wind stress to map file, 0: no, 1: yes
      integer :: airdensity = 0 !< air density to map file, 0: no, 1: yes
      integer :: viu = 1 !< horizontal viscosity to map file, 0: no, 1: yes
      integer :: diu = 1 !< horizontal diffusity to map file, 0: no, 1: yes
      integer :: rho = 1 !< flow density to map file, 0: no, 1: yes
      integer :: q1 = 1 !< flow flux to map file, 0: no, 1: yes
      integer :: q1_1d_sections = 0 !< Main channel and both floodplain flow fluxes to map file, 0: no, 1: yes
      integer :: fw = 0 !< fixed weir energy loss to map file, 0: no, 1: yes
      integer :: spir = 1 !< spiral flow to map file, 0: no, 1: yes
      integer :: tidep = 1 !< tidal potential to map file, 0: no, 1: yes
      integer :: selfal = 1 !< self attraction and loading potential to map file, 0: no, 1: yes
      integer :: int_tides_diss = 1 !< internal tides dissipation to map file, 0: no, 1: yes
      integer :: nudge = 1 !< output nudging to map file, 0: no, 1: yes
      integer :: pure_1d_debug = 0 !< additional Pure1D debugging output to map file, 0: no, 1: yes
      integer :: wav = 1 !< output waves to map file, 0: no, 1: yes
      integer :: wav_hwav = 0 !< output waves to map file for variable hwav,   0: no, 1: yes
      integer :: wav_twav = 0 !< output waves to map file for variable twav,   0: no, 1: yes
      integer :: wav_phiwav = 0 !< output waves to map file for variable phiwav, 0: no, 1: yes
      integer :: dtcell = 0 !< output time steps per cell based on CFL
      integer :: time_wet_on_ground = 0 !< output to map file the cumulative time when water is above ground level, 0: no, 1: yes
      integer :: free_board = 0 !< output freeboard to map file, 0: no, 1: yes
      integer :: depth_on_ground = 0 !< output waterdepth above ground level, 0: no, 1: yes
      integer :: vol_on_ground = 0 !< output volume above ground level, 0: no, 1: yes
      integer :: total_inflow_1d2d = 0 !< output total 1d2d inflow to map file, 0: no, 1: yes
      integer :: total_inflow_lat = 0 !< output total lateral inflow to map file, 0: no, 1: yes
      integer :: s1gradient = 0 !< output water level gradient to map file, 0: no, 1: yes
      integer :: bnd = 0 !< Includes boundary points in map output
      integer :: qin = 0 !< Includes sum of all influxes in map output
      integer :: flow_analysis = 0 !< Write flow analysis output to map file
      integer :: near_field = 0 !< Nearfield related output
      integer :: wqbot3d = 0 !< Write wqbot3d to map file, 0: no, 1: yes
      integer :: sigwav = 0 !< 1: sign wave height on his output; 0: hrms wave height on his output
   end type MapWriteSettings

   type(HisWriteSettings) :: his_write_settings
   type(MapWriteSettings) :: map_write_settings

   logical :: write_numlimdt_file !< Write the total number of times a cell was Courant limiting to <run_id>_numlimdt.xyz file
   integer :: jatekcd !< tek output with wind cd coefficients, 0=no (default), 1=yes
   integer :: jafullgridoutput !< 0: static layer positions, 1: time- and space-varying grid layer data, 2: time- and space-varying grid layer data with CF-bounds
   integer :: jaeulervel !< 0:GLM, 1:Euler velocities
   integer :: jamombal !< records some gradients of primitives 0:no, 1:yes
   integer :: jarstbnd !< Waterlevel, bedlevel and coordinates of boundaries, 0: no, 1: yes
   integer :: jaeverydt !< Write output to map file every dt, based on start and stop from MapInterval, 0=no (default), 1=yes

   logical :: write_surface_data_to_map_file

   ! read from restart
    logical :: use_restart_bedlevel !< Use bed level from restart file (default: true).
    logical :: use_restart_bedcomp !< Use bed composition from restart file (default: true).
    logical :: use_restart_timestep !< Use timestep from restart file (default: true).

   ! Write partition domain file
   integer :: japartdomain !< Write a separate netcdf file for partition domain info., 0: no, 1: yes

   real(kind=dp) :: epswetout !< Waterdepth threshold, above which a cell counts as 'wet'. For output purposes.

   ! Write shape files
   integer :: jashp_crs !< Write a shape file for cross sections
   integer :: jashp_obs !< Write a shape file for observation points
   integer :: jashp_weir !< Write a shape file for weirs
   integer :: jashp_thd !< Write a shape file for thin dams
   integer :: jashp_gate !< Write a shape file for gates
   integer :: jashp_emb !< Write a shape file for Embankments
   integer :: jashp_fxw !< Write a shape file for fixed weirs
   integer :: jashp_src !< Write a shape file for source-sinks
   integer :: jashp_pump !< Write a shape file for pumps
   integer :: jashp_dry !< Write a shape file for dry areas
   integer :: jashp_genstruc !< Write a shape file for general structures
   integer :: jashp_dambreak !< Write a shape file for dam breaks

   integer :: jambawritetxt !< Option to write areas mass balance terms to a txt-file
   integer :: jambawritecsv !< Option to write areas mass balance terms to a csv-file
   integer :: jambawritenetcdf !< Option to write areas mass balance terms to a netCDF-file

   integer :: jambalumpmba !< Lump MBA from/to other areas mass balance terms
   integer :: jambalumpbnd !< Lump MBA boundary mass balance terms
   integer :: jambalumpsrc !< Lump MBA source/sink mass balance terms
   integer :: jambalumpproc !< Lump MBA processes mass balance terms

   integer :: jawriteDFMinterpretedvalues !< Write interpretedvalues
   integer :: jawriteDetailedTimers !< Write detailed timers output file

   ! parameters for nudging
   real(kind=dp) :: Tnudgeuni = 3600.0_dp !< uniform nudge relaxation time

   ! parameters for internal tides dissipation
   real(kind=dp) :: ITcap !< limit to Internal Tides Dissipation / area (J/(m^2 s))

   ! Advection modelling at barriers
   integer :: jabarrieradvection = 1

   ! parameter for bed roughness and transport
   integer :: v2dwbl

   ! parameter for secondary flow
   integer :: ispirparopt ! for visualization

   integer, parameter :: PEROT_STATIC = 0 ! Initialise Perot weights once
   integer, parameter :: PEROT_UPDATE = 1 ! Initialise Perot weights every time-step

contains

   !> Sets ALL (scalar) variables in this module to their default values.
   !! For a reinit prior to flow computation, only call reset_flowparameters() instead.
   subroutine default_flowparameters()
      itstep = 2 ! time step 0=only transport, 1=transport + velocity update, 2=full implicit step_reduce
      iadvec = 33 ! adv type, 0=no, 1= Wenneker vol, qu-udzt array, 2=1, function, 3=Perot in uit, 4=Perot in, 5=3,piaczek
      iadvec1D = 33 ! same, now for 1D links
      iadveccorr1D2D = 0 ! Advection correction of 1D2D link volume (0: none, 1: link volume au*dx')

      ! Reset his and map write settings to default
      his_write_settings = HisWriteSettings()
      map_write_settings = MapWriteSettings()

      maxNonlinearIterations = 100 !< maximal iterations in non linear iteration loop before a time step reduction is applied
      setHorizontalBobsFor1d2d = .false. !< bobs are set to 2d bedlevel, to prevent incorrect storage in sewer system.
      dxDoubleAt1DEndNodes = .true. !< indicates whether a 1D grid cell at the end of a network has to be extended with 0.5*dx
      changeVelocityAtStructures = .false. !< Set the flow velocity at structures in setucxucyucxuucyu to the
      !< flow velocity upstream of the structure
      changeStructureDimensions = .true. !< Change the crestwidth of a structure, in case the crestwidth is larger than the
      !< wet surface width and make sure the crest level is equal or larger than the
      !< bed level of the channel.
      calc_bedlevel_over_inactive_links = .false.
      lincontin = 0 ! 0 = no, 1 = yes linear continuity

      Perot_type = PEROT_AREA_BASED ! Perot weighting type of cell center velocities ucx, ucy

      Perot_weight_update = PEROT_STATIC ! update Perot weights for 1D nodes (0: no (default), 1: yes)

      icorio = 5 ! Coriolis weigthing
      ! (Tx,Ty) = tangential unit vector at u-point
      ! uk      = u1 at layer k,
      ! hu      = hu(2D)                                     ; huk   = hu(L)
      ! hs      = hs(2D)                                     ; hsk   = zws(k) - zws(k-1)
      ! ahu     = alfa(hs) = acL(LL)*hs1 + (1-acL(LL))*hs2   ; ahuk  = alfa(hsk)
      ! hus     = areaweighted( hu) at s point               ; husk  = hus(k)
      ! ahus    = areaweighted(ahu) at s point               ; ahusk = ahus(k)
      ! .       = dotp
      ! avolu   = alfa(vol1)                                 ; avoluk = alfa(vol1(k))

      ! unweighted
      ! 3 : vk = alfa LR (Tx, Ty) . (ucxk , ucyk)              ucxk, ucyk  =   Perotsum (uk), (== ucx,ucy), f node based, fcori
      ! 4 : vk = alfa LR (Tx, Ty) . (ucxk , ucyk)              ucxk, ucyk  =   Perotsum (uk), (== ucx,ucy), f link based, fcor

      ! Olga type weightings
      ! 5 : vk = alfa LR (Tx, Ty) . (ucxqk, ucyqk)             ucxqk,ucyqk = ( Perotsum (uk*huk) )    / hsk Olga
      ! 6 : vk = alfa LR (Tx, Ty) . (ucxqk, ucyqk)             ucxqk,ucyqk = ( Perotsum (uk*hu)  )    / hs

      ! 7 : vk = alfa LR (Tx, Ty) . (ucxqk, ucyqk)             ucxqk,ucyqk = ( Perotsum (uk*ahuk) )   / ahusk
      ! 8 : vk = alfa LR (Tx, Ty) . (ucxqk, ucyqk)             ucxqk,ucyqk = ( Perotsum (uk*ahu)  )   / ahus

      ! 9 : vk = alfa LR (Tx, Ty) . (ucxqk, ucyqk)             ucxqk,ucyqk = ( Perotsum (uk*avoluk) ) / volk
      !10 : vk = alfa LR (Tx, Ty) . (ucxqk, ucyqk)             ucxqk,ucyqk = ( Perotsum (uk*avolu)  ) / vol

      ! David type weightings
      !25 : vk = alfa LR (Tx, Ty) . (ucxk*hsk   , ucyk*hsk )   / huk
      !26 : vk = alfa LR (Tx, Ty) . (ucxk*hs    , ucyk*hs  )   / hu

      !27 : vk = alfa LR (Tx, Ty) . (ucxk*hsk   , ucyk*ahusk ) / ahuk
      !28 : vk = alfa LR (Tx, Ty) . (ucxk*hs    , ucyk*ahus  ) / ahu

      !29 : vk = alfa LR (Tx, Ty) . (ucxk*vol1k , ucyk*vol1k ) / avoluk   identical to advec33
      !30 : vk = alfa LR (Tx, Ty) . (ucxk*vol1  , ucyk*vol1  ) / avolu

      hhtrshcor = 0.0_dp ! 0=no safety on hu/hs in corio

      trshcorio = 1.0 ! below this depth coriolis force scaled down linearly to 0

      jatidep = 1 ! use tide potential forcing yes no

      jaselfal = 0 ! use self attraction and loading yes no
      jaSELFALcorrectWLwithIni = 0 !< correct water level with initial atmospheric pressure in SAL

      ! DOODSONSTART = 55.565D0 ; DOODSONSTOP = 375.575D0 ; Doodsoneps = .00D0    ! standaard TRIWAQ alle 484 cmp
      DOODSONSTART = 55.565_dp
      DOODSONSTOP = 375.575_dp
      Doodsoneps = 0.00_dp !
      ! DOODSONSTART = 57.555D0 ; DOODSONSTOP = 275.555D0 ; Doodsoneps = .03D0    ! Delft3D

      jasecflow = 0 ! include secondary flow (0=no, 1=yes)

      pillar_method = PILLAR_NONE ! Switch for methods for computing bridge pillars

      jaequili = 0 ! equilibrium secondary flow (0=no, 1=yes)

      jacreep = 0 ! Include anti-creep calculation, (0=no, 1=yes)

      jasal = 0 ! Include salinity (autoset by flow_initexternalforcings())

      temperature_model = TEMPERATURE_MODEL_NONE ! Temperature model

      air_sea_interaction_model = AIR_SEA_INTERACTION_MODEL_NONE ! Air-water interaction model
      atmospheric_stability_function = ATMOSPHERIC_STABILITY_FUNCTION_NONE ! Atmospheric stability function
      free_convection = FREE_CONVECTION_OFF ! Free convection model
      salinity_dependent_evaporation_method = SALINITY_DEPENDENT_EVAPORATION_NONE ! Switch for methods for determining salinity_reduction_factor_saturation_humidity
      rain_temperature_method = RAIN_TEMPERATURE_AIR ! Method for determining rain temperature
      rain_temperature_from_dew_point = .false.
      salinity_reduction_factor_saturation_humidity%scalar = 1.0_dp ! Reduction factor for salinity in saturation humidity calculation, 1.0 means no reduction
      sensor_height_wind_velocity = 10.0_dp ! Height of prescribed wind velocity
      sensor_height_air_temperature = 2.0_dp ! Height of prescribed air temperature
      sensor_height_humidity = 2.0_dp ! Height of prescribed humidity
      air_viscous_momentum_coeff = 0.11_dp ! Air viscous momentum coefficient
      air_viscous_heat_coeff = 0.40_dp ! Air viscous heat coefficient
      air_viscous_moisture_coeff = 0.62_dp ! Air viscous moisture coefficient

      janudge = 0 ! temperature and salinity nudging
      jainiwithnudge = 0 !< initialize salinity and temperature with nudge variables

      jarhoxu = 0 ! rho effects in momentum, 0=no, 1=in horizontal adv, 2=+ in vertical adv, 3 = + in pressure term

      jased = 0 ! Include sediment

      jasedtrails = 0 ! Include sedtrail averaging

      jatrt = 0 !< Include alluvial and vegetation roughness (trachytopes)

      jacali = 0 !< Include calibration factor for roughness

      jawave = NO_WAVES ! Include wave model nr

      waveforcing = WAVEFORCING_NO_WAVEFORCES !< Include wave forcing

      jawavestreaming = WAVE_STREAMING_OFF ! Switch on in D3D model: >=1 : streaming mom

      jawavestokes = STOKES_DRIFT_DEPTHUNIFORM ! Vertical Stokes profile: 0=no, 1 = uniform, 2 = second order Stokes profile

      jawavebreakerturbulence = WAVE_BREAKER_TURB_ON ! Add wave-induced production terms in turbulence modelling: 0 = no, 1 = yes

      jawavedelta = WAVE_BOUNDARYLAYER_SANA ! Wave boundary layer formulation: 1=Sana

      jawaveforces = WAVE_FORCES_ON

      jawaveSwartDelwaq = WAVE_WAQ_SHEAR_STRESS_HYD !< communicate to Delwaq taucur + tauwave instead of taucur

      modind = 0 !< Nr of wave-current bed friction model, 9 = vanrijn, 1 = fredsoe, etc like d3d

      jafrculin = 0 !< do not use linear friction

      jafrcInternalTides2D = 0 !< do not use internal tides friction

      javiusp = 0 !< spatially varying eddyviscosity yes/no 1/0

      jadiusp = 0 !< spatially varying eddydiffusivity yes/no 1/0

      jaCdwusp = 0

      ja_wind_speed_factor = 0 !< use wind speed multiplication factor 1/0

      ja_solar_radiation_factor = 0 !< use solar radiation multiplication factor 1/0

      ihorvic = 0 !< 0=no visc, 1=do visc

      iuvfield = 0 ! intialise this velocityfield: 0 = no
      ! 1:u=y**2, 2:idem, 60 deg, 3:rotation, 4=lin, 5=lin 60 deg

      irov = 0 ! 0 : free slip
      ! 1 : partial slip
      ! 2 : no slip
      ! 3 : glass  (mind you, in D3DFLOW 3 means free slip)

      ibedlevmode = BLMODE_DFM !< Default: Compute bed levels solely by ibedlevtyp, i.e., derived from velocity points (or direct bl tiles).

      ibedlevtyp = BEDLEV_TYPE_MEAN ! 1 : Bottom levels at waterlevel cells (=flow nodes), like tiles xz, yz, bl , bob = max(bl left, bl right)
      ! 2 : Bottom levels at velocity points  (=flow links),            xu, yu, blu, bob = blu,    bl = lowest connected link
      ! 3 : Bottom levels at velocity points  (=flow links), using mean network levels xk, yk, zk  bl = lowest connected link
      ! 4 : Bottom levels at velocity points  (=flow links), using min  network levels xk, yk, zk  bl = lowest connected link
      ! 5 : Bottom levels at velocity points  (=flow links), using max  network levels xk, yk, zk  bl = lowest connected link

      blmeanbelow = dmiss
      blminabove = dmiss
      uniformsalinityabovez = dmiss
      uniformsalinitybelowz = dmiss
      upot0 = dmiss
      ukin0 = dmiss
      deltasalinity = dmiss

      ibedlevtyp1D = 3 !< 1 : same, 1D, 1 = tiles, xz(flow)=zk(net), bob(1,2) = max(zkr,zkl) , 3=mean netnode based

      izbndpos = 0 !< 0 : waterlevel boundary location as in D3DFLOW, 1=on network boundary, 2=on specified boundary polyline
      jaupdbndbl = 1 !< Update bl at boundary (1 = update, 0 = no update)

      nonlin1D = 0 !< 1 : non-linear continuity eq, now governed by iproftyp in volsur, 0 for rectan, else 1
      nonlin2D = 0 !< 1 : non-linear continuity eq in 2D, sets nonlin

      iproftypuni = 3 !< 1 : circle, 2 : rectan R=A/P , 3 = rectan, R=H
      iproftypuni5 = -2 !< 1 : circle, 2 : rectan R=A/P , 3 = rectan, R=H
      iproftypuni7 = -2 !< 1 : circle, 2 : rectan R=A/P , 3 = rectan, R=H

      slotw2D = 0.0e-3_dp
      slotw1D = 1.0e-3_dp
      jafullgridoutput = 0 !output grid in compact manner or full manner
      jaeulervel = 0 !GLM velocities

      jaconveyance2D = 1 !

      bedslope = 0.0_dp ! bottom inclination testcases
      Slopedrop2D = 0.0_dp ! Apply droplosses only if local bottom slope > Slopedrop2D, negative = no droplosses
      Drop1D = .false.
      Drop2D = 0.0_dp ! Apply droplosses in 2D yes or no 1 or 0
      Drop3D = 1.0_dp ! Apply droplosses in 3D yes or no 1 or 0
      jacstbnd = 0
      jasourcesink = 1

      cflmx = 0.7_dp ! max Courant nr ()
      teta0 = 0.55_dp ! 1.00d0   ! .52      ! uniform teta in horizontal (),
      ivariableteta = 0 ! 0=fully implicit,   1=teta constant,        2=variable teta
      ! (set teta=1.0)      (set teta=0.51->0.99)   (set teta<0)

      jaLogprofatubndin = 1
      jaLogprofkepsbndin = 0

      limtypsa = 4 ! 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC voor scalar tr-ansport SALINITY
      limtypTM = 4 ! 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC voor scalar transport TEMPERATURE
      limtypsed = 4 ! 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC voor scalar transport SEDIMENT
      limtyphu = 0 ! 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC voor hu WATERHEIGHT AT U POINT
      limtypmom = 4 ! 0=no, 1=minmod, 2=vanleer, 3=koren 4=MC voor MOMENTUM transport
      limtypw = 4

      ifixedweirscheme = 6 !< 0 = no special treatment, setbobs only, 1 = compact stencil, 2 = whole tile lifted, full subgrid weir + factor
      ifixedweirscheme1D2D = 0 !< 0 = use regular fixedweirscheme also on 1D2D links, 1 = iterative 1d2d lateral coupling on 1D2D links
      fixedweircontraction = 1.0_dp !< flow width = flow width*fixedweircontraction
      fixedweirtopwidth = 3.0_dp !< e.g. 4.00 (m)
      fixedweirtopfrictcoef = dmiss !< if .ne. dmiss, use this friction coefficient on top width
      fixedweirtalud = 4.0_dp !< e.g. 1 to 4 talud
      isimplefixedweirs = 1
      ifxedweirfrictscheme = 0 !< 0 = friction based on hu, 1 = friction based on subgrid weirfriction scheme

      iNormalMethod = 0
      jaimplicit = 0
      jafilter = 0
      filterorder = 2
      jacheckmonitor = 0

      sini = 0.0_dp ! uniform initial waterlevel (m),   (uniform bottom level = zkuni)
      waterdepthini1D = dmiss
      uini = 0 ! uniform initial velocity   (m/s)
      salini = 0.0_dp !< uniform initial sal       (ppt)
      temini = 6.0_dp !< uniform initial temp      (degC)
      spirini = 0.0_dp !< uniform initial spirint   (m/s)

      Sal0abovezlev = dmiss !< if not dmiss, only seta salini below this level
      zkdropstep = 1.0e-2_dp !< Amount of bottomlevel to be added with dropland (m)
      sdropstep = 1.0_dp !< Amount of water to be added with dropwater (m)
      uniformhu = dmiss !< Uniformhu

      zbnd = 2.0_dp ! for now only, uniform waterlevel on boundary

      ! parameters controlling flooding/drying/solving
      epshu = 1.0e-4_dp ! minimum waterdepth for setting hu>0
      epshs = 0.2_dp * epshu ! minimum waterdepth for setting cfu
      epsz0 = 1.0e-5_dp ! minimum value for z0
      chkhuexpl = 0.1_dp ! only for step_explicit:  check computed flux beneath this waterdepth
      chkadvd = 0.1_dp ! check advection  for 'drying' below this (upwind) waterdepth
      chkdifd = 0.01_dp ! check diffusion only for jatransportautotimestepdiff == 1
      chkwndd = 0.1_dp ! check windstress              below this waterdepth
      chktempdep = 0.1_dp ! check heatfluxes              below this waterdepth
      testdryflood = 0 ! test different options for drying flooding:
      !                                0 = standard D-Flow FM
      !                                1 = Delft3D-FLOW check in water level points
      !                                2 = Minimum value for VOL1 of ba*epshu in transport equation
      testfixedweirs = 0 ! test different options for fixed weirs:
      !                                0 = original Villemonte (Sieben2010) approach
      !                                1 = 1 = Sieben2007

      jposhchk = 2 ! check for positive waterdepth; 0 = no
      !                                1 = 0.7*dts, just redo
      !                                2 = 1.0*dts, close all links
      !                                3 = 0.7*dts, close all links
      !                                4 = 1.0*dts, reduce au
      !                                5 = 0.7*dts, reduce au
      jsolpos = 0 ! in iterative solver force solution above bottom level
      Icgsolver = 4
      max_preconditioner_reuses = 10
      Noderivedtypes = 5 ! 0=use derived types in gauss and substi, 5=use simple Fortran arrays (faster)

      hwetbed = 0.2_dp ! for case wetbed

      javau = 6 !< vert. adv. u1   : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL, 5=Quick, 6=centerbased upw. expl.
      javakeps = 3 !< vert. adv. keps : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL
      javasal = 6 !< vert. adv. sa1  : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL, 5=switched to 3 for neg stratif, 6=hoexplicit.
      javatem = 6 !< vert. adv. tem1 : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL, 5=switched to 3 for neg stratif.
      javased = 6 !< vert. adv. suspended sediment concentrations : 0=No, 1=UpwexpL, 2=Centralexpl, 3=UpwimpL, 4=CentraLimpL, 5=switched to 3 for neg stratif., 6=higher-order upwind/explicit
      vertical_advection_type = '' !< vertical advection type for tracers and momentum.
      theta_vertical_tracers = 0.0_dp
      jahazlayer = 0 !<
      jaPure1D = 0 !< 0 = org 1D advec, 1 = 1D mom Perot using vol1_f, 2 = 1D mom Perot using vol1, 3,4,5,6,7 = 1D mom on links (2 + Iadvec1D of SOBEK)
      jaJunction1D = 1 !< 0 = org 1D advec at junctions, 1 = junctions follow jaPure1D approach
      JaZlayercenterbedvel = 1
      jastructurelayersactive = 1
      JaZerozbndinflowadvection = 0
      md_flow_solver = 'generic1d2d3d'
      sequence_file = ''
      solver_period_index = 0

      jaanalytic = 0 !< analytic solution available in black sideview => do not also show computed surface in black
      jaustarint = 1 !< 1=integral bed layer velocity,  0=velocity at half bed layer
      Eddyviscositybedfacmax = 0.0_dp !< eddyviscosityatbed = min(eddyviscosityatbed, eddyviscosityatbedfacmax*eddyviscosityatbed+1 )
      Eddyviscositysurfacmax = 0.0_dp !< eddyviscosityatbed = min(eddyviscosityatsur, eddyviscosityatseufacmax*eddyviscosityatsur-1 )
      inisal2D = 0 !< 1 if specified through meteo module
      initem2D = 0 !< 1 if specified through meteo module
      inised2D = 0 !< 1 if specified through meteo module
      inivel = 0 !< initial velocities prescribed (1) or not (other)

      toplayminthick = 0.01_dp ! minimum top layer thickness (m)

      jbasqbnddownwindhs = 0 !< 0 : original hu on qbnd, 1 = downwind hs on qbnd

      ! Vertical Forester filter is turned off by default for salinity and temperature (value 0)
      max_iterations_vertical_forester_sal = 0
      max_iterations_vertical_forester_tem = 0

      salmax = 0.0_dp !< filter if sal > maxsal
      ! Remaining of variables is handled in reset_flowparameters()
      ! call reset_flowparameters()

      jaupwindsrc = 1
      jalogsolverconvergence = 0
      jalogtransportsolverlimiting = 0

      write_numlimdt_file = .false.

      write_surface_data_to_map_file = .false.

      use_restart_bedlevel = .true.
      use_restart_bedcomp = .true.
      use_restart_timestep = .true.

      epswetout = epshs ! the same as numerical threshold to counts as 'wet'.
      jatekcd = 1 ! wind cd coeffs on tek
      jarstbnd = 1
      jaeverydt = 0
      japartdomain = 0
      jashp_crs = 0
      jashp_obs = 0
      jashp_weir = 0
      jashp_thd = 0
      jashp_gate = 0
      jashp_emb = 0
      jashp_fxw = 0
      jashp_src = 0
      jashp_pump = 0
      jashp_dry = 0
      jashp_genstruc = 0
      jashp_dambreak = 0
      jambawritetxt = 1
      jambawritecsv = 0
      jambawritenetcdf = 0

      jambalumpmba = 0
      jambalumpbnd = 0
      jambalumpsrc = 0
      jambalumpproc = 0

      jawriteDFMinterpretedvalues = 0
      jawriteDetailedTimers = 0

      ispirparopt = 1

      Tnudgeuni = 3600.0_dp !< uniform nudge relaxation time (s)
      ITcap = 0.0_dp !< limit to Internal Tides Dissipation / area (J/(m^2 s))

      jatransportautotimestepdiff = 0
      implicitdiffusion2D = 0

      jadpuopt = 1
      jaextrapbl = 0

      call reset_flowparameters()
   end subroutine default_flowparameters

   !> Resets only flowparameters variables intended for a restart of an existing flow simulation (same MDU).
   !! Upon loading of new model/MDU, call default_flowparameters() instead.
   subroutine reset_flowparameters()
   end subroutine reset_flowparameters

   !> Converts an air-sea interaction model string to its corresponding integer representation.
   subroutine convert_air_sea_interaction_model_string_to_integer(model_string, model_integer)
      ! Arguments
      character(len=*), intent(in) :: model_string !< String representation of the air-sea interaction model.
      integer, intent(out) :: model_integer !< Integer representation of the air-sea interaction model.

      select case (trim(str_tolower(model_string)))
      case ('none')
         model_integer = AIR_SEA_INTERACTION_MODEL_NONE
      case ('most')
         model_integer = AIR_SEA_INTERACTION_MODEL_MOST
      case default
         model_integer = -1
      end select

   end subroutine convert_air_sea_interaction_model_string_to_integer

   !> Converts an air-sea interaction model integer to its corresponding string representation.
   subroutine convert_air_sea_interaction_model_integer_to_string(model_integer, model_string)
      ! Arguments
      integer, intent(in) :: model_integer !< Integer representation of the air-sea interaction model.
      character(len=*), intent(out) :: model_string !< String representation of the air-sea interaction model.

      select case (model_integer)
      case (AIR_SEA_INTERACTION_MODEL_NONE)
         model_string = 'none'
      case (AIR_SEA_INTERACTION_MODEL_MOST)
         model_string = 'most'
      case default
         model_string = ''
      end select

   end subroutine convert_air_sea_interaction_model_integer_to_string

   !> Converts an atmospheric stability function string to its corresponding integer representation.
   subroutine convert_atmospheric_stability_function_string_to_integer(model_string, model_integer)
      ! Arguments
      character(len=*), intent(in) :: model_string !< String representation of the stability function.
      integer, intent(out) :: model_integer !< Integer representation of the stability function.

      select case (trim(str_tolower(model_string)))
      case ('none')
         model_integer = ATMOSPHERIC_STABILITY_FUNCTION_NONE
      case ('ecmwf')
         model_integer = ATMOSPHERIC_STABILITY_FUNCTION_ECMWF
      case default
         model_integer = -1
      end select

   end subroutine convert_atmospheric_stability_function_string_to_integer

   !> Converts an atmospheric stability function integer to its corresponding string representation.
   subroutine convert_atmospheric_stability_function_integer_to_string(model_integer, model_string)
      ! Arguments
      integer, intent(in) :: model_integer !< Integer representation of the stability function.
      character(len=*), intent(out) :: model_string !< String representation of the stability function.

      select case (model_integer)
      case (ATMOSPHERIC_STABILITY_FUNCTION_NONE)
         model_string = 'none'
      case (ATMOSPHERIC_STABILITY_FUNCTION_ECMWF)
         model_string = 'ecmwf'
      case default
         model_string = ''
      end select

   end subroutine convert_atmospheric_stability_function_integer_to_string

   !> Converts a free convection model string to its corresponding integer representation.
   subroutine convert_free_convection_string_to_integer(model_string, model_integer)
      ! Arguments
      character(len=*), intent(in) :: model_string !< String representation of the free convection model.
      integer, intent(out) :: model_integer !< Integer representation of the free convection model.

      select case (trim(str_tolower(model_string)))
      case ('off')
         model_integer = FREE_CONVECTION_OFF
      case ('on')
         model_integer = FREE_CONVECTION_ON
      case default
         model_integer = -1
      end select

   end subroutine convert_free_convection_string_to_integer

   !> Converts a free convection model integer to its corresponding string representation.
   subroutine convert_free_convection_integer_to_string(model_integer, model_string)
      ! Arguments
      integer, intent(in) :: model_integer !< Integer representation of the free convection model.
      character(len=*), intent(out) :: model_string !< String representation of the free convection model.

      select case (model_integer)
      case (FREE_CONVECTION_OFF)
         model_string = 'off'
      case (FREE_CONVECTION_ON)
         model_string = 'on'
      case default
         model_string = ''
      end select

   end subroutine convert_free_convection_integer_to_string

   !> Converts a salinity dependent evaporation method string to its corresponding integer representation.
   subroutine convert_salinity_dependent_evaporation_method_string_to_integer(method_string, method_integer)
      ! Arguments
      character(len=*), intent(in) :: method_string !< String representation of the salinity dependent evaporation method.
      integer, intent(out) :: method_integer !< Integer representation of the salinity dependent evaporation method.

      select case (trim(str_tolower(method_string)))
      case ('none')
         method_integer = SALINITY_DEPENDENT_EVAPORATION_NONE
      case ('constant')
         method_integer = SALINITY_DEPENDENT_EVAPORATION_CONSTANT
      case ('linear')
         method_integer = SALINITY_DEPENDENT_EVAPORATION_LINEAR
      case default
         method_integer = -1
      end select

   end subroutine convert_salinity_dependent_evaporation_method_string_to_integer

   !> Converts a salinity dependent evaporation method integer to its corresponding string representation.
   subroutine convert_salinity_dependent_evaporation_method_integer_to_string(method_integer, method_string)
      ! Arguments
      integer, intent(in) :: method_integer !< Integer representation of the salinity dependent evaporation method.
      character(len=*), intent(out) :: method_string !< String representation of the salinity dependent evaporation method.

      select case (method_integer)
      case (SALINITY_DEPENDENT_EVAPORATION_NONE)
         method_string = 'none'
      case (SALINITY_DEPENDENT_EVAPORATION_CONSTANT)
         method_string = 'constant'
      case (SALINITY_DEPENDENT_EVAPORATION_LINEAR)
         method_string = 'linear'
      case default
         method_string = ''
      end select

   end subroutine convert_salinity_dependent_evaporation_method_integer_to_string

   !> Converts a rain temperature method string to its corresponding integer representation.
   subroutine convert_rain_temperature_string_to_integer(method_string, method_integer)
      ! Arguments
      character(len=*), intent(in) :: method_string !< String representation of the rain temperature method.
      integer, intent(out) :: method_integer !< Integer representation of the rain temperature method.

      select case (trim(str_tolower(method_string)))
      case ('airtemperature')
         method_integer = RAIN_TEMPERATURE_AIR
      case ('wetbulbtemperature')
         method_integer = RAIN_TEMPERATURE_WET_BULB
      case default
         method_integer = -1
      end select

   end subroutine convert_rain_temperature_string_to_integer

   !> Converts a rain temperature method integer to its corresponding string representation.
   subroutine convert_rain_temperature_integer_to_string(method_integer, method_string)
      ! Arguments
      integer, intent(in) :: method_integer !< Integer representation of the rain temperature method.
      character(len=*), intent(out) :: method_string !< String representation of the rain temperature method.

      select case (method_integer)
      case (RAIN_TEMPERATURE_AIR)
         method_string = 'airTemperature'
      case (RAIN_TEMPERATURE_WET_BULB)
         method_string = 'wetBulbTemperature'
      case default
         method_string = ''
      end select

   end subroutine convert_rain_temperature_integer_to_string

end module m_flowparameters
