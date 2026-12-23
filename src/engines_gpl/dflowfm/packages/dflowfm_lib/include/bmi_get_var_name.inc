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

  select case(var_index)
  case(0)
     var_name = "DFM_COMM_DFMWORLD"
  case(1)
     var_name = "iglobal_s"
  case(2)
     var_name = "hwav"
  case(3)
     var_name = "twav"
  case(4)
     var_name = "twavcom"
  case(5)
     var_name = "uorb"
  case(6)
     var_name = "bodsed"
  case(7)
     var_name = "dpsed"
  case(8)
     var_name = "msed"
  case(9)
     var_name = "thlyr"
  case(10)
     var_name = "rsedeq"
  case(11)
     var_name = "sbcx"
  case(12)
     var_name = "sbcy"
  case(13)
     var_name = "sbwx"
  case(14)
     var_name = "sbwy"
  case(15)
     var_name = "sscx"
  case(16)
     var_name = "sscy"
  case(17)
     var_name = "sswx"
  case(18)
     var_name = "sswy"
  case(19)
     var_name = "taucr"
  case(20)
     var_name = "tetacr"
  case(21)
     var_name = "InterceptThickness"
  case(22)
     var_name = "InterceptHs"
  case(23)
     var_name = "PotEvap"
  case(24)
     var_name = "ActEvap"
  case(25)
     var_name = "infilt"
  case(26)
     var_name = "infiltcap"
  case(27)
     var_name = "horton_state"
  case(28)
     var_name = "shx"
  case(29)
     var_name = "shy"
  case(30)
     var_name = "shi"
  case(31)
     var_name = "zsp"
  case(32)
     var_name = "zsp0"
  case(33)
     var_name = "zspc"
  case(34)
     var_name = "zspc0"
  case(35)
     var_name = "v0ship"
  case(36)
     var_name = "v1ship"
  case(37)
     var_name = "qinship"
  case(38)
     var_name = "vicushp"
  case(39)
     var_name = "shL"
  case(40)
     var_name = "shB"
  case(41)
     var_name = "shd"
  case(42)
     var_name = "stuw"
  case(43)
     var_name = "fstuw"
  case(44)
     var_name = "stuwmx"
  case(45)
     var_name = "roer"
  case(46)
     var_name = "froer"
  case(47)
     var_name = "roermx"
  case(48)
     var_name = "wx"
  case(49)
     var_name = "wy"
  case(50)
     var_name = "rain"
  case(51)
     var_name = "evap"
  case(52)
     var_name = "qext"
  case(53)
     var_name = "qextreal"
  case(54)
     var_name = "vextcum"
  case(55)
     var_name = "rainuni"
  case(56)
     var_name = "numlatsg"
  case(57)
     var_name = "qplat"
  case(58)
     var_name = "qqlat"
  case(59)
     var_name = "balat"
  case(60)
     var_name = "qplatCum"
  case(61)
     var_name = "qplatCumPre"
  case(62)
     var_name = "qplatAve"
  case(63)
     var_name = "qLatReal"
  case(64)
     var_name = "qLatRealCum"
  case(65)
     var_name = "qLatRealCumPre"
  case(66)
     var_name = "qLatRealAve"
  case(67)
     var_name = "n1latsg"
  case(68)
     var_name = "n2latsg"
  case(69)
     var_name = "nnlat"
  case(70)
     var_name = "kclat"
  case(71)
     var_name = "Qsunmap"
  case(72)
     var_name = "spatial_secchi_depth"
  case(73)
     var_name = "zbndz"
  case(74)
     var_name = "zbndu"
  case(75)
     var_name = "zbndq"
  case(76)
     var_name = "turbulent_kinetic_energy_wu_old"
  case(77)
     var_name = "turbulent_kinetic_energy_wu"
  case(78)
     var_name = "turkin1"
  case(79)
     var_name = "turbulent_kinetic_energy_dissipation_rate_wu_old"
  case(80)
     var_name = "turbulent_kinetic_energy_dissipation_rate_wu"
  case(81)
     var_name = "turbulent_kinetic_energy_ws_old"
  case(82)
     var_name = "turbulent_kinetic_energy_ws"
  case(83)
     var_name = "turbulent_kinetic_energy_dissipation_rate_ws_old"
  case(84)
     var_name = "turbulent_kinetic_energy_dissipation_rate_ws"
  case(85)
     var_name = "vicwws"
  case(86)
     var_name = "vicwws_total"
  case(87)
     var_name = "difwws"
  case(88)
     var_name = "difwws_total"
  case(89)
     var_name = "sum_of_discharge_times_turbulent_kinetic_energy_ws"
  case(90)
     var_name = "sum_of_discharge_times_turbulent_dissipation_ws"
  case(91)
     var_name = "sum_of_inflowing_discharges_ws"
  case(92)
     var_name = "rnveg"
  case(93)
     var_name = "diaveg"
  case(94)
     var_name = "cfuveg"
  case(95)
     var_name = "alfaveg"
  case(96)
     var_name = "stemdens"
  case(97)
     var_name = "stemdiam"
  case(98)
     var_name = "stemheight"
  case(99)
     var_name = "Cdvegsp"
  case(100)
     var_name = "zws"
  case(101)
     var_name = "kbot"
  case(102)
     var_name = "ktop"
  case(103)
     var_name = "Lbot"
  case(104)
     var_name = "Ltop"
  case(105)
     var_name = "laydefnr"
  case(106)
     var_name = "laytyp"
  case(107)
     var_name = "laymx"
  case(108)
     var_name = "nrlayn"
  case(109)
     var_name = "nlaybn"
  case(110)
     var_name = "zslay"
  case(111)
     var_name = "wflaynod"
  case(112)
     var_name = "indlaynod"
  case(113)
     var_name = "dkx"
  case(114)
     var_name = "sdkx"
  case(115)
     var_name = "ustb"
  case(116)
     var_name = "ustw"
  case(117)
     var_name = "ustbc"
  case(118)
     var_name = "s0"
  case(119)
     var_name = "s1"
  case(120)
     var_name = "s1max"
  case(121)
     var_name = "a0"
  case(122)
     var_name = "a1"
  case(123)
     var_name = "vol1"
  case(124)
     var_name = "vol0"
  case(125)
     var_name = "vol1_f"
  case(126)
     var_name = "vol0_f"
  case(127)
     var_name = "hs"
  case(128)
     var_name = "ucx"
  case(129)
     var_name = "ucy"
  case(130)
     var_name = "ucz"
  case(131)
     var_name = "ucmag"
  case(132)
     var_name = "ucx_mor"
  case(133)
     var_name = "ucy_mor"
  case(134)
     var_name = "sa1"
  case(135)
     var_name = "satop"
  case(136)
     var_name = "sabot"
  case(137)
     var_name = "tem1"
  case(138)
     var_name = "u1"
  case(139)
     var_name = "u_to_umain"
  case(140)
     var_name = "q1"
  case(141)
     var_name = "q1_main"
  case(142)
     var_name = "q1_floodplain1"
  case(143)
     var_name = "q1_floodplain2"
  case(144)
     var_name = "map_fixed_weir_energy_loss"
  case(145)
     var_name = "au"
  case(146)
     var_name = "au_main"
  case(147)
     var_name = "au_floodplain1"
  case(148)
     var_name = "au_floodplain2"
  case(149)
     var_name = "hydraulic_radius"
  case(150)
     var_name = "hydraulic_radius_main"
  case(151)
     var_name = "hydraulic_radius_floodplain1"
  case(152)
     var_name = "hydraulic_radius_floodplain2"
  case(153)
     var_name = "flow_width"
  case(154)
     var_name = "flow_width_main"
  case(155)
     var_name = "flow_width_floodplain1"
  case(156)
     var_name = "flow_width_floodplain2"
  case(157)
     var_name = "au_nostrucs"
  case(158)
     var_name = "hu"
  case(159)
     var_name = "frcu"
  case(160)
     var_name = "frcu_mor"
  case(161)
     var_name = "czu_main"
  case(162)
     var_name = "czu_floodplain1"
  case(163)
     var_name = "czu_floodplain2"
  case(164)
     var_name = "dynveg"
  case(165)
     var_name = "viusp"
  case(166)
     var_name = "diusp"
  case(167)
     var_name = "fu"
  case(168)
     var_name = "ru"
  case(169)
     var_name = "bb"
  case(170)
     var_name = "dd"
  case(171)
     var_name = "ndxi"
  case(172)
     var_name = "ndx1db"
  case(173)
     var_name = "kfs"
  case(174)
     var_name = "bare"
  case(175)
     var_name = "ba_mor"
  case(176)
     var_name = "bl"
  case(177)
     var_name = "bl_min"
  case(178)
     var_name = "lnx1D"
  case(179)
     var_name = "lnxi"
  case(180)
     var_name = "lnx1Db"
  case(181)
     var_name = "lnx"
  case(182)
     var_name = "ln"
  case(183)
     var_name = "LLkkk"
  case(184)
     var_name = "lncn"
  case(185)
     var_name = "kcu"
  case(186)
     var_name = "iadv"
  case(187)
     var_name = "dx"
  case(188)
     var_name = "wu"
  case(189)
     var_name = "wu_mor"
  case(190)
     var_name = "wu1D2D"
  case(191)
     var_name = "hh1D2D"
  case(192)
     var_name = "bob"
  case(193)
     var_name = "bob0"
  case(194)
     var_name = "blup"
  case(195)
     var_name = "xu"
  case(196)
     var_name = "yu"
  case(197)
     var_name = "vort"
  case(198)
     var_name = "xzw"
  case(199)
     var_name = "yzw"
  case(200)
     var_name = "xk"
  case(201)
     var_name = "yk"
  case(202)
     var_name = "zk"
  case(203)
     var_name = "kn"
  case(204)
     var_name = "numk"
  case(205)
     var_name = "zbnd1d2d1"
  case(206)
     var_name = "zbnd1d2d0"
  case(207)
     var_name = "zcrest1d2d"
  case(208)
     var_name = "edgenumbers1d2d"
  case(209)
     var_name = "kbnd1d2d"
  case(210)
     var_name = "width_1d"
  case(211)
     var_name = "qzeta_1d2d"
  case(212)
     var_name = "qlat_1d2d"
  case(213)
     var_name = "qtotal_1d2d"
  case(214)
     var_name = "is_sumvalsnd"
  case(215)
     var_name = "is_maxvalsnd"
  case(216)
     var_name = "is_dtint"
  case(217)
     var_name = "ndx2d"
  case(218)
     var_name = "ndx"
  case(219)
     var_name = "xz"
  case(220)
     var_name = "yz"
  case(221)
     var_name = "ba"
  case(222)
     var_name = "ndx1d"
  end select

