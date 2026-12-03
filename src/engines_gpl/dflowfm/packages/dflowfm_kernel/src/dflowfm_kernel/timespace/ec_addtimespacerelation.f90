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

submodule(m_meteo) m_ec_addtimespacerelation

   implicit none

contains
   ! ==========================================================================
   !> Replacement function for FM's meteo1 'addtimespacerelation' function.
   module logical function ec_addtimespacerelation(name, x, y, mask, vectormax, filename, filetype, method, operand, &
                                                   xyen, z, pzmin, pzmax, pkbot, pktop, targetIndex, forcingfile, srcmaskfile, &
                                                   dtnodal, quiet, varname, varname2, data_value, targetMaskSelect, &
                                                   tgt_data1, tgt_data2, tgt_data3, tgt_data4, &
                                                   tgt_item1, tgt_item2, tgt_item3, tgt_item4, &
                                                   multuni1, multuni2, multuni3, multuni4, target_location, averaging_input)
      use m_fm_wq_processes_sub, only: get_waqinputname
      use m_ec_module, only: ecFindFileReader, ec_filetype_to_conv_type ! TODO: Refactor this private data access (UNST-703).
      use m_ec_filereader_read, only: ecParseARCinfoMask
      use m_flowparameters, only: jawave
      use m_sferic, only: jsferic
      use m_missing, only: dmiss
      use m_flowtimes, only: refdate_mjd
      use string_module, only: str_upper, str_tolower, strcmpi
      use timespace_parameters
      use timespace
      use fm_external_forcings_utils, only: get_tracername, get_sedfracname, get_constituent_name
      use m_transportdata, only: NAMLEN
      use timespace_read, only: maxnamelen
      use precision, only: dp
      use unstruc_messages, only: callback_msg
      use m_waveconst
      use m_unit_utils, only: is_correct_unit

      character(len=*), intent(in) :: name !< Name for the target Quantity, possibly compounded with a tracer name.
      real(kind=dp), dimension(:), intent(in) :: x !< Array of x-coordinates for the target ElementSet.
      real(kind=dp), dimension(:), intent(in) :: y !< Array of y-coordinates for the target ElementSet.
      integer, intent(in) :: vectormax !< Vector max (length of data values at each element location).
      integer, dimension(:), intent(in) :: mask !< Array of masking values for the target ElementSet.
      character(len=*), intent(in) :: filename !< File name of meteo data file.
      integer, intent(in) :: filetype !< FM's filetype enumeration.
      integer, intent(in) :: method !< FM's method enumeration.
      integer, intent(in) :: operand !< FM's operand enumeration.
      real(kind=dp), optional, intent(in) :: xyen(:, :) !< FM's distance tolerance / cellsize of ElementSet.
      real(kind=dp), dimension(:), optional, intent(in), target :: z !< FM's array of z/sigma coordinates
      real(kind=dp), dimension(:), optional, pointer :: pzmin !< FM's array of minimal z coordinate
      real(kind=dp), dimension(:), optional, pointer :: pzmax !< FM's array of maximum z coordinate
      integer, dimension(:), intent(in), optional, pointer :: pkbot
      integer, dimension(:), intent(in), optional, pointer :: pktop
      integer, optional, intent(in) :: targetIndex !< target position or rank of (complete!) vector in target array
      character(len=*), optional, intent(in) :: forcingfile !< file containing the forcing data for pli-file 'filename'
      character(len=*), optional, intent(in) :: srcmaskfile !< file containing mask applicable to the arcinfo source data
      real(kind=dp), optional, intent(in) :: dtnodal !< update interval for nodal factors
      logical, optional, intent(in) :: quiet !< When .true., in case of errors, do not write the errors to screen/dia at the end of the routine.
      character(len=*), optional, intent(in) :: varname !< variable name within filename
      character(len=*), optional, intent(in) :: varname2 !< variable name within filename
      real(hp), optional, intent(in) :: data_value !< Scalar constant data value used instead of filename/forcingfile.
      character(len=1), optional, intent(in) :: targetMaskSelect !< 'i'nside (default) or 'o'utside mask polygons
      real(kind=dp), dimension(:), optional, pointer :: tgt_data1 !< optional pointer to the storage location for target data 1 field
      real(kind=dp), dimension(:), optional, pointer :: tgt_data2 !< optional pointer to the storage location for target data 2 field
      real(kind=dp), dimension(:), optional, pointer :: tgt_data3 !< optional pointer to the storage location for target data 3 field
      real(kind=dp), dimension(:), optional, pointer :: tgt_data4 !< optional pointer to the storage location for target data 4 field
      integer, optional, intent(inout), target :: tgt_item1 !< optional target item ID 1
      integer, optional, intent(inout), target :: tgt_item2 !< optional target item ID 2
      integer, optional, intent(inout), target :: tgt_item3 !< optional target item ID 3
      integer, optional, intent(inout), target :: tgt_item4 !< optional target item ID 4
      integer, optional, intent(inout), target :: multuni1 !< multiple uni item ID 1
      integer, optional, intent(inout), target :: multuni2 !< multiple uni item ID 2
      integer, optional, intent(inout), target :: multuni3 !< item ID 3
      integer, optional, intent(inout), target :: multuni4 !< item ID 4
      integer, optional, intent(in) :: target_location !< FM mesh location represented by the target coordinates.
      type(t_averaging_input), optional, intent(in) :: averaging_input !< Averaging settings for sample forcing.
      !
      integer :: ec_filetype !< EC-module's enumeration.
      integer :: ec_convtype !< EC-module's convType_ enumeration.
      integer :: ec_method !< EC-module's interpolate_ enumeration.
      integer :: ec_operand !< EC-module's operand_ enumeration.
      !
      integer :: fileReaderId !< Unique FileReader id.
      integer :: quantityId !< Unique Quantity id.
      integer :: elementSetId !< Unique ElementSet id.
      integer :: fieldId !< Unique Field id.
      integer :: fieldId_2 !< Unique Field id.
      integer :: fieldId_3 !< Unique Field id.
      integer :: fieldId_4 !< Unique Field id.
      integer :: converterId !< Unique Converter id.
      integer :: connectionId !< Unique Connection id.
      integer :: sourceItemId !< Unique source item id.
      integer :: sourceItemId_2 !< Unique additional second source item id.
      integer :: sourceItemId_3 !< Unique additional third source item id.
      integer :: sourceItemId_4 !< Unique additional fourth source item id.
      integer :: ndx
      !
      character(len=maxnamelen) :: sourceItemName !< name of source item (as created by provider)
      character(len=maxnamelen) :: target_name !< Unstruc target name derived from user-specified name
      character(len=maxnamelen) :: location !< location (name) as specified in the LOCATION field of the new EXT-file
      integer, pointer :: targetItemPtr1 => null() !< pointer to the target item id
      integer, pointer :: targetItemPtr2 => null() !< pointer to optional second target item id (e.g. in case of windxy)
      integer, pointer :: targetItemPtr3 => null() !< pointer to optional third target item id (e.g. in case of spiderweb)
      integer, pointer :: targetItemPtr4 => null() !< pointer to optional fourth target item id (e.g. in case of hacs)
      real(kind=dp), dimension(:), pointer :: dataPtr1 => null() !< Pointer to FM's 1D data arrays.
      real(kind=dp), dimension(:), pointer :: dataPtr2 => null() !< Pointer to FM's optional extra 1D data array (e.g. in case of windxy)
      real(kind=dp), dimension(:), pointer :: dataPtr3 => null() !< Pointer to FM's optional third 1D data array (e.g. in case of spiderweb)
      real(kind=dp), dimension(:), pointer :: dataPtr4 => null() !< Pointer to FM's optional fourth 1D data array (e.g. in case of hacs)
      type(tEcFileReader), pointer :: fileReaderPtr => null() !<
      integer, dimension(:), allocatable :: sample_mask
      integer :: sample_field_id

      logical :: success
      logical :: quiet_
      character(len=NAMTRACLEN) :: trname, sfname, qidname
      character(len=NAMLEN) :: constituent_name
      character(len=20) :: waqinput
      character(len=:), allocatable :: selector
      integer, external :: findname
      type(tEcMask) :: srcmask

      integer :: itargetMaskSelect !< 1:targetMaskSelect='i' or absent, 0:targetMaskSelect='o'
      logical :: exist, opened, withCharnock, withStress, quantity_found
      logical :: source_connection_created

      real(kind=dp) :: relrow, relcol
      real(kind=dp), allocatable :: transformcoef(:)
      integer :: row0, row1, col0, col1, ncols, nrows, issparse, Ndatasize
      character(len=128) :: txt1, txt2, txt3
      real(kind=dp), pointer :: inputptr => null()

      call clear_ec_message()
      ec_addtimespacerelation = .false.
      if (present(quiet)) then
         quiet_ = quiet
      else
         quiet_ = .false. ! Default: print errors at the end of routine, if no success
      end if

      ndx = size(x)

      ! ========================================================
      ! Translate FM's enumerations to EC-module's enumerations.
      ! ========================================================
      call filetype_fm_to_ec(filetype, ec_filetype)
      if (ec_filetype == provFile_undefined) then
         write (msgbuf, '(a,i0,a)') 'm_meteo::ec_addtimespacerelation: Unsupported filetype ''', filetype, &
            ''' for quantity '''//trim(name)//''' and file '''//trim(filename)//'''.'
         call err_flush()
         return
      end if
      call method_fm_to_ec(method, ec_method)
      if (ec_filetype == provFile_samples .and. method == METHOD_AVERAGING) then
         ec_method = interpolate_averaging
      end if
      if (ec_method == interpolate_unknown) then
         write (msgbuf, '(a,i0,a)') 'm_meteo::ec_addtimespacerelation: Unsupported method ''', method, &
            ''' for quantity '''//trim(name)//''' and file '''//trim(filename)//'''.'
         call err_flush()
         return
      end if
      call operand_fm_to_ec(operand, ec_operand)
      if (ec_operand == EC_OPERAND_UNDEFINED) then
         write (msgbuf, '(a,i0,a)') 'm_meteo::ec_addtimespacerelation: Unsupported operand ''', operand, &
            ''' for quantity '''//trim(name)//''' and file '''//trim(filename)//'''.'
         call err_flush()
         return
      end if

      ! =================================================
      ! Convert ext file names to accepted Unstruc names.
      ! =================================================
      ! Name conversion: (targetname=qidname==name for all names, except name=tracerbndfoo --> qidname=tracerbnd)
      qidname = name
      call get_tracername(name, trname, qidname)
      call get_sedfracname(name, sfname, qidname)
      call get_waqinputname(name, waqinput, qidname)
      call get_constituent_name(name, constituent_name, qidname)
      target_name = qidname

      call clear_ec_message()

      ! ============================================================
      ! Prepare the sample field or create the file reader and source items.
      ! ============================================================
      location = filename
      if (ec_filetype == provFile_samples) then
         if (vectormax /= 1 .or. present(z) .or. present(targetIndex)) then
            call set_ec_message('Sample forcing requires a single scalar value per horizontal target point.')
            goto 1234
         end if
         if (.not. prepare_sample_field(filename, ec_method, x, y, mask, sample_field_id, sample_mask, &
                                        target_location, averaging_input)) then
            goto 1234
         end if
      else if (ec_filetype == provFile_bc) then
         ! NOTE: In .bc files, the quantity name must include a tracer/sedfrac/waq function/constituent name, so use original name:
         if (.not. ecCreateInitializeBCFileReader(ecInstancePtr, forcingfile, location, name, &
                                                  refdate_mjd, tzone, ec_second, fileReaderId)) then

            if (.not. quiet_) then
               message = dump_ec_message_stack(LEVEL_WARN, callback_msg)
            end if
            message = 'Could not add time-space relation for forcing '''//trim(name)//''' at location '''//trim(location)// &
                      ''' from file '''//trim(forcingfile)//'''. Check that the file is readable and contains the requested quantity.'
            call mess(LEVEL_ERROR, message)

            goto 1234
         end if
      else
         !success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename, refdate_mjd, tzone, ec_second, name, forcingfile=forcingfile, dtnodal=dtnodal)
         !success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename, refdate_mjd, tzone, ec_second, name, forcingfile=forcingfile)
         ! ============================================================
         ! For the remaining types, construct the fileReader and source Items here.
         ! ============================================================
         ! first see if the file has already been opened
         inquire (file=trim(fileName), exist=exist, opened=opened)
         if (opened .and. ec_fileType == provFile_spiderweb) then ! double file access not allowed when using the Gnu compiler
            fileReaderPtr => ecFindFileReader(ecInstancePtr, fileName)
            if (.not. associated(fileReaderPtr)) then
               continue
            end if
            fileReaderId = fileReaderPtr%id
         else
            !success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename, refdate_mjd, tzone, ec_second, name, dtnodal=dtnodal, varname=varname)
            fileReaderId = ecCreateFileReader(ecInstancePtr)

            fileReaderPtr => ecFindFileReader(ecInstancePtr, fileReaderId) ! TODO: Refactor this private data access (UNST-703).

            fileReaderPtr%vectormax = vectormax

            if (present(forcingfile)) then
               if (present(dtnodal)) then
                  success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename, refdate_mjd, tzone, ec_second, name, forcingfile=forcingfile, dtnodal=dtnodal / 86400.0_dp)
               else
                  success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename, refdate_mjd, tzone, ec_second, name, forcingfile=forcingfile)
               end if
               !message = dump_ec_message_stack(LEVEL_WARN,callback_msg)
               if (.not. success) then
                  goto 1234
               end if
               if (ecAtLeastOnePointIsCorrection) then ! TODO: Refactor this shortcut (UNST-180).
                  ecAtLeastOnePointIsCorrection = .false. ! TODO: Refactor this shortcut (UNST-180).
                  ec_addtimespacerelation = .true.
                  return
               end if
            else
               !success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename, refdate_mjd, tzone, ec_second, name, varname=varname)
               if (name == 'qhbnd') then
                  ec_filetype = provFile_qhtable
                  success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename(1:index(filename, '.'))//'qh', refdate_mjd, tzone, ec_second, name)
               else
                  if (present(dtnodal)) then
                     success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename, refdate_mjd, tzone, ec_second, name, dtnodal=dtnodal / 86400.0_dp, varname=varname)
                  else
                     success = ecSetFileReaderProperties(ecInstancePtr, fileReaderId, ec_filetype, filename, refdate_mjd, tzone, ec_second, name, data_value=data_value, varname=varname, varname2=varname2)
                  end if
                  if (.not. success) then
                     ! message = ecGetMessage()
                     ! message = dump_ec_message_stack(LEVEL_WARN,callback_msg)
                     ! NOTE: do all error dumping (if any) at the end of this routine at label 1234

                     ! NOTE: in relation to WAVE: all calling WAVE-related routines now pass quiet=.true. to this addtimespace routine.
                     ! When running online with WAVE and the first WAVE calculation is after the first DFlowFM calculation,
                     ! this message will be generated. This must be a warning: notify the user that DFlowFM is going to do
                     ! a calculation with zero wave values. This message should be written every time step, until proper
                     ! wave data is available. The user has to check whether this behaviour is as expected.
                     goto 1234
                  end if
               end if
            end if
         end if
      end if

      ! ==============================
      ! Construct the target Quantity.
      ! ==============================
      quantityId = ecCreateQuantity(ecInstancePtr)
      if (.not. ecSetQuantity(ecInstancePtr, quantityId, name=target_name, units=' ', vectormax=vectormax)) then
         goto 1234
      end if

      ! ================================
      ! Construct the target ElementSet.
      ! ================================
      elementSetId = ecCreateElementSet(ecInstancePtr)

      if (ec_filetype == provFile_poly_tim) then
         success = ecSetElementSetType(ecInstancePtr, elementSetId, elmSetType_polytim)
      else
         if (jsferic == 0) then
            success = ecSetElementSetType(ecInstancePtr, elementSetId, elmSetType_cartesian)
         else
            success = ecSetElementSetType(ecInstancePtr, elementSetId, elmSetType_spheric)
         end if
      end if

      if (success) then
         success = ecSetElementSetXArray(ecInstancePtr, elementSetId, x)
      end if
      if (success) then
         success = ecSetElementSetYArray(ecInstancePtr, elementSetId, y)
      end if
      if (success) then
         success = ecSetElementSetNumberOfCoordinates(ecInstancePtr, elementSetId, size(x))
      end if
      if (present(xyen)) then
         if (success) then
            success = ecSetElementSetXyen(ecInstancePtr, elementSetId, xyen)
         end if
      end if

      if (present(z)) then ! 3D
         if (present(pzmin) .and. present(pzmax)) then ! implicitly means: target elt z-type == SIGMA
            if (success) then
               success = ecSetElementSetZArray(ecInstancePtr, elementSetId, z, pzmin=pzmin, pzmax=pzmax, Lpointer_=.true.)
            end if
            if (success) then
               success = ecSetElementSetvptyp(ecInstancePtr, elementSetID, BC_VPTYP_PERCBED) ! sigma layers
            end if
         else if (present(pkbot) .and. present(pktop)) then ! implicitly means: target elt z-type == Z WITH sparse kbot/ktop storage
            if (success) then
               success = ecSetElementSetZArray(ecInstancePtr, elementSetId, z, Lpointer_=.true.)
            end if
            if (success) then
               success = ecSetElementSetKbotKtop(ecInstancePtr, elementSetId, pkbot, pktop, Lpointer_=.true.)
            end if
            if (success) then
               success = ecSetElementSetvptyp(ecInstancePtr, elementSetID, BC_VPTYP_ZDATUM) ! z-layers
            end if
         else
            ! ERROR .. TODO: LR
         end if

      end if

      if (.not. success) then
         goto 1234
      end if

      ! ==============================================
      ! Construct the target field and the target item
      ! ==============================================
      ! determine which target item (id) will be created, and which FM data array has to be used

      quantity_found = fm_ext_force_name_to_ec_item(trname, sfname, waqinput, constituent_name, qidname, targetItemPtr1, targetItemPtr2, targetItemPtr3, targetItemPtr4, &
                                                    dataPtr1, dataPtr2, dataPtr3, dataPtr4)

      if (.not. quantity_found .and. .not. present(tgt_item1)) then
         return ! a target item must be supplied from either source
      end if

      ! we don not want to override fm_ext_force_name_to_ec_item result, unless multuni is present.
      if (present(tgt_item1) .and. (present(multuni1) .or. .not. quantity_found)) then
         targetItemPtr1 => tgt_item1
      end if
      if (present(tgt_item2) .and. (present(multuni2) .or. .not. quantity_found)) then
         targetItemPtr2 => tgt_item2
      end if
      if (present(tgt_item3) .and. (present(multuni3) .or. .not. quantity_found)) then
         targetItemPtr3 => tgt_item3
      end if
      if (present(tgt_item4) .and. (present(multuni4) .or. .not. quantity_found)) then
         targetItemPtr4 => tgt_item4
      end if

      if (present(tgt_data1)) then
         if (associated(tgt_data1)) then
            dataPtr1 => tgt_data1
         end if
      end if
      if (present(tgt_data2)) then
         if (associated(tgt_data2)) then
            dataPtr2 => tgt_data2
         end if
      end if
      if (present(tgt_data3)) then
         if (associated(tgt_data3)) then
            dataPtr3 => tgt_data3
         end if
      end if
      if (present(tgt_data4)) then
         if (associated(tgt_data4)) then
            dataPtr4 => tgt_data4
         end if
      end if

      ! When a multuni item is provided from the call site, we assume that those
      ! multuni1..4 item(s) are the ones to be used. Any targetItemPtr1..4 just set
      ! above by fm_ext_force_name_to_ec_item() should never resolve to the same
      ! registered item (e.g., item_lateraldischarge), causing a self-loop in the EC
      ! connection graph. Therefore, UNset the child targetItemPtr1..4 below.

      ! Create the field and the target item, and if needed additional ones.
      fieldId = ecCreateField(ecInstancePtr)
      success = ecSetField1dArray(ecInstancePtr, fieldId, dataPtr1)
      if (success) then
         success = ecSetFieldMissingValue(ecInstancePtr, fieldId, dmiss)
      end if
      if (success) then
         success = createItem(ecInstancePtr, targetItemPtr1, quantityId, elementSetId, fieldId)
      end if
      if (present(multuni1)) then ! if multiple-uni item(s) specified:
         if (multuni1 < 0) then
            multuni1 = ecInstanceCreateItem(ecInstancePtr)
            if (.not. ecSetItemRole(ecInstancePtr, multuni1, itemType_target)) then
               return
            end if
         end if
         connectionId = ecCreateConnection(ecInstancePtr)
         if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, targetItemPtr1)) then
            return ! connecting source to new converter
         end if
         if (.not. ecAddConnectionTargetItem(ecInstancePtr, connectionId, multuni1)) then
            return ! connecting multuni1 as target item to the new converter
         end if
         if (.not. ecCopyItemProperty(ecInstancePtr, multuni1, targetItemPtr1, 'quantityPtr')) then
            return ! copying the quantity pointer to the multi uni item
         end if
         if (.not. ecAddItemConnection(ecInstancePtr, multuni1, connectionId)) then
            return ! adding the new converter to multuni1
         end if
      end if
      if (associated(targetItemPtr2)) then
         ! second field (e.g. for 'windxy')
         fieldId_2 = ecCreateField(ecInstancePtr)
         if (success) then
            success = ecSetField1dArray(ecInstancePtr, fieldId_2, dataPtr2)
         end if
         if (success) then
            success = ecSetFieldMissingValue(ecInstancePtr, fieldId_2, dmiss)
         end if
         if (success) then
            success = createItem(ecInstancePtr, targetItemPtr2, quantityId, elementSetId, fieldId_2)
         end if
         if (present(multuni2)) then ! if multiple-uni item(s) specified:
            if (multuni2 < 0) then
               multuni2 = ecInstanceCreateItem(ecInstancePtr)
               if (.not. ecSetItemRole(ecInstancePtr, multuni2, itemType_target)) then
                  return
               end if
            end if
            connectionId = ecCreateConnection(ecInstancePtr)
            if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, targetItemPtr2)) then
               return ! connecting source to new converter
            end if
            if (.not. ecAddConnectionTargetItem(ecInstancePtr, connectionId, multuni2)) then
               return ! connecting multuni1 as target item to the new converter
            end if
            if (.not. ecCopyItemProperty(ecInstancePtr, multuni2, targetItemPtr2, 'quantityPtr')) then
               return ! copying the quantity pointer to the multi uni item
            end if
            if (.not. ecAddItemConnection(ecInstancePtr, multuni2, connectionId)) then
               return ! adding the new converter to multuni1
            end if
         end if
      end if
      if (associated(targetItemPtr3)) then
         ! third field (e.g. for 'airpressure_windx_windy'
         fieldId_3 = ecCreateField(ecInstancePtr)
         if (success) then
            success = ecSetField1dArray(ecInstancePtr, fieldId_3, dataPtr3)
         end if
         if (success) then
            success = ecSetFieldMissingValue(ecInstancePtr, fieldId_3, dmiss)
         end if
         if (success) then
            success = createItem(ecInstancePtr, targetItemPtr3, quantityId, elementSetId, fieldId_3)
         end if
         if (present(multuni3)) then ! if multiple-uni item(s) specified:
            if (multuni3 < 0) then
               multuni3 = ecInstanceCreateItem(ecInstancePtr)
               if (.not. ecSetItemRole(ecInstancePtr, multuni3, itemType_target)) then
                  return
               end if
            end if
            connectionId = ecCreateConnection(ecInstancePtr)
            if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, targetItemPtr3)) then
               return ! connecting source to new converter
            end if
            if (.not. ecAddConnectionTargetItem(ecInstancePtr, connectionId, multuni3)) then
               return ! connecting multuni1 as target item to the new converter
            end if
            if (.not. ecCopyItemProperty(ecInstancePtr, multuni3, targetItemPtr3, 'quantityPtr')) then
               return ! copying the quantity pointer to the multi uni item
            end if
            if (.not. ecAddItemConnection(ecInstancePtr, multuni3, connectionId)) then
               return ! adding the new converter to multuni1
            end if
         end if
      end if
      if (associated(targetItemPtr4)) then
         ! fourth field (e.g. for 'humidity_airtemperature_cloudiness_solarradiation'
         fieldId_4 = ecCreateField(ecInstancePtr)
         if (success) then
            success = ecSetField1dArray(ecInstancePtr, fieldId_4, dataPtr4)
         end if
         if (success) then
            success = ecSetFieldMissingValue(ecInstancePtr, fieldId_4, dmiss)
         end if
         if (success) then
            success = createItem(ecInstancePtr, targetItemPtr4, quantityId, elementSetId, fieldId_4)
         end if
         if (present(multuni4)) then ! if multiple-uni item(s) specified:
            if (multuni4 < 0) then
               multuni4 = ecInstanceCreateItem(ecInstancePtr)
               if (.not. ecSetItemRole(ecInstancePtr, multuni4, itemType_target)) then
                  return
               end if
            end if
            connectionId = ecCreateConnection(ecInstancePtr)
            if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, targetItemPtr4)) then
               return ! connecting source to new converter
            end if
            if (.not. ecAddConnectionTargetItem(ecInstancePtr, connectionId, multuni4)) then
               return ! connecting multuni1 as target item to the new converter
            end if
            if (.not. ecCopyItemProperty(ecInstancePtr, multuni4, targetItemPtr4, 'quantityPtr')) then
               return ! copying the quantity pointer to the multi uni item
            end if
            if (.not. ecAddItemConnection(ecInstancePtr, multuni4, connectionId)) then
               return ! adding the new converter to multuni1
            end if
         end if
      end if

      if (.not. success) then
         goto 1234
      end if

      ! ==========================
      ! Construct a new Converter.
      ! ==========================
      ec_convtype = ec_filetype_to_conv_type(ec_filetype, name)
      if (ec_convtype == convType_undefined) then
         call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported converter.')
         return
      end if

      converterId = ecCreateConverter(ecInstancePtr)

      select case (str_tolower(trim(target_name)))
      case ('shiptxy', 'movingstationtxy', 'discharge_salinity_temperature_sorsin', 'pump', 'valve1d', 'damlevel', 'gateloweredgelevel', 'generalstructure', 'lateral_discharge', 'dambreaklevelsandwidths', 'sourcesink_discharge', 'sourcesink_constituentdelta', 'bubblescreen_discharge')
         ! for the FM 'target' arrays, the index is provided by the caller
         if (.not. present(targetIndex)) then
            message = 'Internal program error: missing targetIndex for quantity '''//trim(target_name)
            call mess(LEVEL_ERROR, message)
            return
         end if
         success = initializeConverter(ecInstancePtr, converterId, ec_convtype, EC_OPERAND_REPLACE_ELEMENT, ec_method)
         if (success) then
            success = ecSetConverterElement(ecInstancePtr, converterId, targetIndex)
         end if
      case ('qhbnd')
         ! count qh boundaries
         n_qhbnd = n_qhbnd + 1
         inputptr => atqh_all(n_qhbnd)
         success = initializeConverter(ecInstancePtr, converterId, ec_convtype, EC_OPERAND_REPLACE_ELEMENT, interpolate_passthrough, inputptr=inputptr)
         if (success) then
            success = ecSetConverterElement(ecInstancePtr, converterId, n_qhbnd)
         end if
         ! Each qhbnd polytim file replaces exactly one element in the target data array.
         ! Converter will put qh value in target_array(n_qhbnd)
      case ('windx', 'windy', 'windxy', 'stressxy', 'airpressure', 'airpressure_windx_windy', 'airdensity', &
            'airpressure_windx_windy_charnock', 'charnock', 'airpressure_stressx_stressy', 'humidity', 'dewpoint', 'airtemperature', &
            'cloudiness', 'solarradiation', 'longwaveradiation', 'sensibleheatflux', 'latentheatflux', 'seasurfacetemperature')
         if (present(srcmaskfile)) then
            if (ec_filetype == provFile_arcinfo .or. ec_filetype == provFile_curvi) then
               if (.not. ecParseARCinfoMask(srcmaskfile, srcmask, fileReaderPtr)) then
                  write (msgbuf, '(3a)') 'Error while reading mask file ''', trim(srcmaskfile), '''.'
                  call err_flush()
                  return
               end if
               if (.not. initializeConverter(ecInstancePtr, converterId, ec_convtype, ec_operand, ec_method, srcmask=srcmask)) then
                  write (msgbuf, '(5a)') 'Error while setting mask to converter (file=''', trim(srcmaskfile), ''', associated with meteo file ''', trim(filename), '''.'
                  call err_flush()
                  return
               end if
            end if
         else
            if (ec_filetype == provFile_bc .and. target_name == 'windxy') then
               fileReaderPtr => ecSupportFindFileReader(ecInstancePtr, fileReaderId)
               associate (column_units => fileReaderPtr%bc%quantity%column_units)
                  if (is_correct_unit('velocity', column_units(2)) .and. is_correct_unit('velocity', column_units(3))) then
                     ! windxy is defined by wind in x and wind in y direction
                     ec_convtype = convtype_uniform
                  else if (is_correct_unit('velocity', column_units(2)) .and. is_correct_unit('from_direction', column_units(3))) then
                     ec_convtype = convtype_unimagdir
                  else
                     msgbuf = 'incorrect units found in bc file concerning the input for windxy. Only the combinations "ms-1, ms-1"'// &
                              ' or "ms-1, degree" are allowed.'
                     call err_flush()
                  end if
               end associate
            end if
            success = initializeConverter(ecInstancePtr, converterId, ec_convtype, ec_operand, ec_method)
         end if
      case ('rainfall')
         if (present(srcmaskfile)) then
            if (allocated(srcmask%msk)) then
               deallocate (srcmask%msk)
            end if
            allocate (srcmask%msk(ndx))
            if (allocated(transformcoef)) then
               deallocate (transformcoef)
            end if
            allocate (transformcoef(1))
            if (present(targetMaskSelect)) then
               if (targetMaskSelect == 'i') then
                  itargetMaskSelect = 1
               else
                  itargetMaskSelect = 0
               end if
            else
               itargetMaskSelect = 1
            end if
            if (itargetMaskSelect == 1) then
               transformcoef = 1.0_dp
               srcmask%msk = 0
            else
               transformcoef = 0.0_dp
               srcmask%msk = 1
            end if

            success = timespaceinitialfield_int(x, y, srcmask%msk, ndx, srcmaskfile, inside_polygon, operand, transformcoef) ! zie meteo module
            if (.not. success) then
               write (msgbuf, '(3a)') 'Error while reading mask file ''', trim(srcmaskfile), '''.'
               call err_flush()
               return
            end if
            if (.not. initializeConverter(ecInstancePtr, converterId, ec_convtype, ec_operand, ec_method, srcmask=srcmask)) then
               write (msgbuf, '(5a)') 'Error while setting mask to converter (file=''', trim(srcmaskfile), ''', associated with meteo file ''', trim(filename), '''.'
               call err_flush()
               return
            end if
            if (allocated(srcmask%msk)) then
               deallocate (srcmask%msk)
            end if
            if (allocated(transformcoef)) then
               deallocate (transformcoef)
            end if
         else
            success = initializeConverter(ecInstancePtr, converterId, ec_convtype, ec_operand, ec_method)
         end if
      case default
         success = initializeConverter(ecInstancePtr, converterId, ec_convtype, ec_operand, ec_method)
         if (present(targetindex)) then
            success = ecSetConverterElement(ecInstancePtr, converterId, targetindex)
         end if
      end select

      if (.not. success) then
         goto 1234
      end if

      ! ================================================================
      ! Construct a new Connection, and connect source and target Items.
      ! ================================================================
      connectionId = ecCreateConnection(ecInstancePtr)

      if (ec_filetype == provFile_samples) then
         if (.not. ecSetConnectionTargetMask(ecInstancePtr, connectionId, sample_mask)) then
            goto 1234
         end if
      else
         if (.not. ecSetConnectionTargetMask(ecInstancePtr, connectionId, mask)) then
            goto 1234
         end if
      end if

      if (.not. ecSetConnectionConverter(ecInstancePtr, connectionId, converterId)) then
         goto 1234
      end if

      if (ec_filetype == provFile_samples) then
         if (.not. connect_sample_source_to_targets(connectionId, elementSetId, sample_field_id, &
                                                    targetItemPtr1, targetItemPtr2, targetItemPtr3, targetItemPtr4)) then
            goto 1234
         end if
         if (present(tgt_item1) .and. associated(targetItemPtr1)) then
            tgt_item1 = targetItemPtr1
         end if
         ec_addtimespacerelation = .true.
         return
      end if

      ! determine the source item's name
      ! note 1: this can be determined (and be improved) when creating the file reader
      ! note 2: the source item's name is set in the select case switch below. In some cases
      !         of this switch ('special cases') the source-target connections is established
      !         immediatly, and sourceItemName is NOT set.
      !         So the generic 'connect source and target' statements after the switch are
      !         only executed if sourceItemName IS set.
      !
      sourceItemName = ' '

      sourceItemId = 0
      sourceItemId_2 = 0
      sourceItemId_3 = 0
      sourceItemId_4 = 0
      source_connection_created = .false.

      selector = str_tolower(trim(target_name))
      if (ec_filetype == provFile_datavalue .and. .not. associated(targetItemPtr2)) then
         ! Skip special handling in case a `data_value` is applied to a scalar target.
         ! Clobber the `selector` to force the `select case` below to branch into the `default` case.
         selector = ''
      end if

      select case (selector)
      case ('shiptxy', 'movingstationtxy', 'discharge_salinity_temperature_sorsin')
         if (checkFileType(ec_filetype, provFile_uniform, target_name)) then
            ! the file reader will have created an item called 'uniform_item'
            sourceItemName = 'uniform_item'
         else if (checkFileType(ec_filetype, provFile_bc, target_name)) then
            sourceItemName = target_name
         else
            return
         end if

      case ('pump', 'generalstructure', 'damlevel', 'valve1d', 'gateloweredgelevel', 'lateral_discharge', 'dambreaklevelsandwidths')
         if (checkFileType(ec_filetype, provFile_uniform, target_name)) then
            !
            ! *.tim file
            !
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'uniform_item')
            if (sourceItemId == ec_undef_int) then
               ! Add something to the EC message stack about missing source item
               return
            end if
            if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)) then
               return
            end if
         else if (checkFileType(ec_filetype, provFile_bc, target_name)) then
            !
            ! *.bc file
            !
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, target_name)
            if (sourceItemId == ec_undef_int) then
               ! Add something to the EC message stack about missing source item
               return
            end if
            if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)) then
               return
            end if
         else if (checkFileType(ec_filetype, provFile_fourier, target_name)) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'period')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'magnitude')
            sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'phase')
            if ((sourceItemId == ec_undef_int) .or. (sourceItemId_2 == ec_undef_int) .or. (sourceItemId_3 == ec_undef_int)) then
               ! Add something to the EC message stack about missing source item
               return
            else
               if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)) then
                  return
               end if
               if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)) then
                  return
               end if
               if (.not. ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)) then
                  return
               end if
            end if
         else if (checkFileType(ec_filetype, provFile_poly_tim, target_name)) then
            sourceItemName = 'polytim_item'
         else
            ! Add something to the EC message stack about mismatching filetype bla bla
            return
         end if
         if (.not. ecAddConnectionTargetItem(ecInstancePtr, connectionId, targetItemPtr1)) then
            return
         end if
         if (.not. ecAddItemConnection(ecInstancePtr, targetItemPtr1, connectionId)) then
            return
         end if
         if (sourceItemName == ' ') then
            source_connection_created = .true.
         end if
      case ('qhbnd')
         if ((.not. checkFileType(ec_filetype, provFile_poly_tim, target_name)) .and. &
             (.not. checkFileType(ec_filetype, provFile_qhtable, target_name)) .and. &
             (.not. checkFileType(ec_filetype, provFile_bc, target_name))) then
            return
         end if
         if (ec_filetype == provFile_poly_tim) then
            sourceItemName = 'polytim_item'
         else if (ec_filetype == provFile_bc .or. ec_filetype == provFile_qhtable) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'discharge')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'waterlevel')
            sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'slope')
            sourceItemId_4 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'crossing')
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_4)
            end if
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, targetItemPtr1)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, targetItemPtr1, connectionId)
            end if
            if (.not. success) then
               goto 1234
            end if
            source_connection_created = .true.
         end if
      case ('velocitybnd', 'dischargebnd', 'waterlevelbnd', 'salinitybnd', 'tracerbnd', &
            'neumannbnd', 'riemannbnd', 'absgenbnd', 'outflowbnd', &
            'temperaturebnd', 'sedimentbnd', 'tangentialvelocitybnd', 'uxuyadvectionvelocitybnd', &
            'normalvelocitybnd', 'criticaloutflowbnd', 'weiroutflowbnd', 'sedfracbnd')
         if ((.not. checkFileType(ec_filetype, provFile_poly_tim, target_name)) .and. &
             (.not. checkFileType(ec_filetype, provFile_bc, target_name))) then
            return
         end if
         if (ec_filetype == provFile_poly_tim) then
            sourceItemName = 'polytim_item'
         else if (ec_filetype == provFile_bc) then
            sourceItemName = name
            call str_upper(sourceItemName)
         end if
      case ('rainfall')
         ! the name of the source item depends on the file reader
         if (ec_filetype == provFile_uniform) then
            sourceItemName = 'uniform_item'
         else if (ec_filetype == provFile_bc) then
            sourceItemName = 'RAINFALL'
         else if (ec_filetype == provFile_netcdf) then
            sourceItemName = 'precipitation_amount'
         else if (ec_filetype == provFile_curvi) then
            sourceItemName = 'curvi_source_item_1'
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity rainfall.')
            return
         end if
         if (.not. (ecQuantitySet(ecInstancePtr, quantityId, timeint=timeint_rainfall))) then
            return
         end if
      case ('rainfall_rate')
         ! the name of the source item depends on the file reader
         if (ec_filetype == provFile_uniform) then
            sourceItemName = 'uniform_item'
         else if (ec_filetype == provFile_bc) then
            sourceItemName = 'RAINFALL_RATE'
         else if (ec_filetype == provFile_netcdf) then
            sourceItemName = 'rainfall_rate'
         else if (ec_filetype == provFile_curvi) then
            sourceItemName = 'curvi_source_item_1'
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity rainfall_rate.')
            return
         end if
      case ('hrms', 'tp', 'tps', 'rtp', 'dir', 'fx', 'fy', 'wsbu', 'wsbv', 'mx', 'my', 'dissurf', 'diswcap', 'ubot')
         ! the name of the source item created by the file reader will be the same as the ext.force. quant name
         sourceItemName = target_name
         ! this file contains wave data
         if (jawave == WAVE_SWAN_ONLINE) then
            ! wave data is read from a com.nc file produced by D-Waves which contains one time field only
            fileReaderPtr%one_time_field = .true.
         end if
      case ('wavedirection')
         ! Direction interpolation is weighted by significant wave height and
         ! therefore requires two matched source and target items.
         if (ec_filetype /= provFile_netcdf) then
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity wavedirection.')
            return
         end if
         sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'sea_surface_wave_from_direction')
         sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'sea_surface_wave_significant_height')
         if (sourceItemId == ec_undef_int .or. sourceItemId_2 == ec_undef_int) then
            call mess(LEVEL_ERROR, 'm_meteo::ec_addtimespacerelation: NetCDF source items for quantity '''//trim(target_name)//''' are incomplete.')
            goto 1234
         end if
         success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
         if (success) then
            success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, targetItemPtr1)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, targetItemPtr2)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, targetItemPtr1, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, targetItemPtr2, connectionId)
         end if
         if (.not. success) then
            goto 1234
         end if
         source_connection_created = .true.
      case ('airpressure')
         if (ec_filetype == provFile_spiderweb) then ! other filetypes are handled generically
            sourceItemName = 'p_drop'
         end if
      case ('stressxy')
         if (ec_filetype == provFile_netcdf) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'surface_downward_eastward_stress')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'surface_downward_northward_stress')
            if (sourceItemId == ec_undef_int .or. sourceItemId_2 == ec_undef_int) then
               goto 1234
            end if
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: stressxy only implemented for NetCDF.')
            return
         end if
         success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
         if (success) then
            success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_stressxy_x)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_stressxy_y)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_stressxy_x, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_stressxy_y, connectionId)
         end if
         if (.not. success) then
            goto 1234
         end if
         source_connection_created = .true.
      case ('windxy')
         ! special case: m:n converter, (for now) handle here in case switch
         if (ec_filetype == provFile_unimagdir) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'uniform_item')
            success = (sourceItemId /= ec_undef_int)
            if (.not. success) then
               goto 1234
            end if
         else if (ec_filetype == provFile_uniform) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'uniform_item')
            success = (sourceItemId /= ec_undef_int)
            if (.not. success) then
               goto 1234
            end if
         else if (ec_filetype == provFile_bc) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'WINDXY')
            success = (sourceItemId /= ec_undef_int)
            if (.not. success) then
               goto 1234
            end if
         else if (ec_filetype == provFile_netcdf) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'eastward_wind')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'northward_wind')
            success = (sourceItemId /= ec_undef_int .and. sourceItemId_2 /= ec_undef_int)
            if (.not. success) then
               goto 1234
            end if
         else if (ec_filetype == provFile_spiderweb) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'windspeed')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'winddirection')
            success = (sourceItemId /= ec_undef_int .and. sourceItemId_2 /= ec_undef_int)
            if (.not. success) then
               goto 1234
            end if
         else if (ec_filetype == provFile_datavalue) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'windxy')
            success = (sourceItemId /= ec_undef_int)
            if (.not. success) then
               goto 1234
            end if
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity windxy.')
            return
         end if
         if (success) then
            success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
         end if
         if (sourceItemId_2 > 0) then
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
            end if
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_windxy_x)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_windxy_y)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_windxy_x, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_windxy_y, connectionId)
         end if
         if (.not. success) then
            goto 1234
         end if
         source_connection_created = .true.
      case ('airpressure_windx_windy', 'airpressure_windx_windy_charnock', 'airpressure_stressx_stressy')
         withCharnock = (target_name == 'airpressure_windx_windy_charnock')
         withStress = (target_name == 'airpressure_stressx_stressy')
         ! special case: m:n converter, (for now) handle seperately
         if (ec_filetype == provFile_curvi) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_1')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_2')
            sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_3')
         else if (ec_filetype == provFile_spiderweb) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'windspeed')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'winddirection')
            sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'p_drop')
         else if (ec_filetype == provFile_netcdf) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'air_pressure')
            if (.not. withStress) then
               sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'eastward_wind')
               sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'northward_wind')
            else
               sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'surface_downward_eastward_stress')
               sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'surface_downward_northward_stress')
            end if
            if (withCharnock) then
               sourceItemId_4 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'charnock')
               if (sourceItemId_4 == ec_undef_int) then
                  goto 1234
               end if
            end if
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity '//trim(target_name)//'.')
            return
         end if
         if (sourceItemId == ec_undef_int .or. sourceItemId_2 == ec_undef_int .or. sourceItemId_3 == ec_undef_int) then
            goto 1234
         end if
         success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
         if (success) then
            success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
         end if
         if (success) then
            success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)
         end if
         if (success .and. withCharnock) then
            success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_4)
         end if
         if (ec_filetype == provFile_curvi .or. ec_filetype == provFile_netcdf) then
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_apwxwy_p)
            end if
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_apwxwy_x)
            end if
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_apwxwy_y)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_apwxwy_p, connectionId)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_apwxwy_x, connectionId)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_apwxwy_y, connectionId)
            end if
            if (withCharnock) then
               if (success) then
                  success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_apwxwy_c)
               end if
               if (success) then
                  success = ecAddItemConnection(ecInstancePtr, item_apwxwy_c, connectionId)
               end if
            end if
         else if (ec_filetype == provFile_spiderweb) then
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_apwxwy_x)
            end if
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_apwxwy_y)
            end if
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_apwxwy_p)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_apwxwy_x, connectionId)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_apwxwy_y, connectionId)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_apwxwy_p, connectionId)
            end if
         end if
         if (.not. success) then
            goto 1234
         end if
         source_connection_created = .true.
      case ('humidity_airtemperature_cloudiness')
         ! special case: m:n converter, (for now) handle seperately
         if (ec_filetype == provFile_curvi .or. ec_filetype == provFile_uniform .or. ec_filetype == provFile_netcdf) then
            if (ec_filetype == provFile_curvi) then
               sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_1')
               sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_2')
               sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_3')
               if (sourceItemId == ec_undef_int .or. sourceItemId_2 == ec_undef_int .or. sourceItemId_3 == ec_undef_int) then
                  goto 1234
               end if
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
               if (success) then
                  success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
               end if
               if (success) then
                  success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)
               end if
            else if (ec_filetype == provFile_uniform) then
               sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'uniform_item')
               if (sourceItemId == ec_undef_int) then
                  goto 1234
               end if
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            else if (ec_filetype == provFile_netcdf) then
               sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'relative_humidity')
               sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'air_temperature')
               sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'cloud_area_fraction')
               if (sourceItemId == ec_undef_int .or. sourceItemId_2 == ec_undef_int .or. sourceItemId_3 == ec_undef_int) then
                  goto 1234
               end if
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
               if (success) then
                  success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
               end if
               if (success) then
                  success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)
               end if
            end if
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_hac_humidity)
            end if
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_hac_air_temperature)
            end if
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_hac_cloudiness)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_hac_humidity, connectionId)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_hac_air_temperature, connectionId)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, item_hac_cloudiness, connectionId)
            end if
            if (.not. success) then
               goto 1234
            end if
            source_connection_created = .true.
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity humidity_airtemperature_cloudiness.')
            return
         end if
      case ('humidity_airtemperature_cloudiness_solarradiation')
         ! special case: m:n converter, (for now) handle seperately
         if (ec_filetype == provFile_curvi) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_1')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_2')
            sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_3')
            sourceItemId_4 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'curvi_source_item_4')
            if (sourceItemId == ec_undef_int .or. sourceItemId_2 == ec_undef_int .or. &
                sourceItemId_3 == ec_undef_int .or. sourceItemId_4 == ec_undef_int) then
               goto 1234
            end if
            success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_4)
            end if
         else if (ec_filetype == provFile_uniform) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'uniform_item')
            if (sourceItemId == ec_undef_int) then
               goto 1234
            end if
            success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
         else if (ec_filetype == provFile_netcdf) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'relative_humidity')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'air_temperature')
            sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'cloud_area_fraction')
            sourceItemId_4 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'surface_net_downward_shortwave_flux')
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_4)
            end if
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity '//trim(target_name)//'.')
            return
         end if

         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_hacs_relative_humidity)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_hacs_air_temperature)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_hacs_cloudiness)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_hacs_solar_radiation)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_hacs_relative_humidity, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_hacs_air_temperature, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_hacs_cloudiness, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_hacs_solar_radiation, connectionId)
         end if
         if (.not. success) then
            goto 1234
         end if
         source_connection_created = .true.
      case ('dewpoint_airtemperature_cloudiness')
         if (ec_filetype == provFile_netcdf) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'dew_point_temperature')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'air_temperature')
            sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'cloud_area_fraction')
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)
            end if
            if (.not. success) then
               goto 1234
            end if
         else if (ec_filetype == provFile_uniform) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'uniform_item')
            success = (sourceItemId /= ec_undef_int)
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            end if
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity '//trim(target_name)//'.')
            return
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_dac_dew_point_temperature)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_dac_air_temperature)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_dac_cloudiness)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_dac_dew_point_temperature, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_dac_air_temperature, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_dac_cloudiness, connectionId)
         end if
         if (.not. success) then
            goto 1234
         end if
         source_connection_created = .true.
      case ('dewpoint_airtemperature_cloudiness_solarradiation')
         if (ec_filetype == provFile_netcdf) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'dew_point_temperature')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'air_temperature')
            sourceItemId_3 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'cloud_area_fraction')
            sourceItemId_4 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'surface_net_downward_shortwave_flux')
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_3)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_4)
            end if
         else if (ec_filetype == provFile_uniform) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'uniform_item')
            success = (sourceItemId /= ec_undef_int)
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            end if
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity '//trim(target_name)//'.')
            return
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_dacs_dew_point_temperature)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_dacs_air_temperature)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_dacs_cloudiness)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_dacs_solar_radiation)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_dacs_dew_point_temperature, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_dacs_air_temperature, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_dacs_cloudiness, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_dacs_solar_radiation, connectionId)
         end if
         if (.not. success) then
            goto 1234
         end if
         source_connection_created = .true.
      case ('nudge_salinity_temperature', 'nudgesalinitytemperature')
         if (ec_filetype == provFile_netcdf) then
            sourceItemId = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'sea_water_potential_temperature')
            sourceItemId_2 = ecFindItemInFileReader(ecInstancePtr, fileReaderId, 'sea_water_salinity')
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
            end if
            if (success) then
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId_2)
            end if
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity '//trim(target_name)//'.')
            return
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_nudge_temperature)
         end if
         if (success) then
            success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, item_nudge_salinity)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_nudge_temperature, connectionId)
         end if
         if (success) then
            success = ecAddItemConnection(ecInstancePtr, item_nudge_salinity, connectionId)
         end if
         if (.not. success) then
            goto 1234
         end if
         source_connection_created = .true.
      case ('waqfunction')
         if (ec_filetype == provFile_uniform) then
            sourceItemName = 'uniform_item'
         else if (ec_filetype == provFile_bc) then
            sourceItemName = name
            call str_upper(sourceItemName)
         else
            return
         end if
      case ('waqsegmentfunction')
         ! the name of the source item depends on the file reader
         if (ec_filetype == provFile_netcdf) then
            sourceItemName = name
         else
            call mess(LEVEL_FATAL, 'm_meteo::ec_addtimespacerelation: Unsupported filetype for quantity '''//trim(name)//'''')
            return
         end if
      case ('initialtracer')
         if (ec_filetype == provFile_netcdf) then
            sourceItemName = name(14:)
         end if
      case default
         ! Simple quantities use the generic source connection below.
      end select

      if (sourceItemName /= ' ') then
         ! not a special case, connect source and target
         block
            integer, dimension(:), allocatable :: sourceItemIds
            integer :: idIdx
            ! with nesting there can be more than one source item now. But the first is always the main one
            ! The second is made for nesting to be able to interpolate z-values in time
            sourceItemIds = ecFindItemsInFileReader(ecInstancePtr, fileReaderId, sourceItemName)
            if (size(sourceItemIds) == 0) then
               call mess(LEVEL_ERROR, 'm_meteo::ec_addtimespacerelation: No source item '''//trim(sourceItemName)//''' found for quantity '''//trim(target_name)//'''.')
               goto 1234
            else
               do idIdx = 1, size(sourceItemIds)
                  sourceItemId = sourceItemIds(idIdx)
                  success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
                  if (.not. success) then
                     goto 1234
                  end if
                  if (present(targetIndex)) then
                     if (.not. checkVectorMax(ecInstancePtr, sourceItemId, targetItemPtr1)) then
                        goto 1234
                     end if
                  end if
               end do

               if (success) then
                  success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, targetItemPtr1)
               end if
               if (success) then
                  success = ecAddItemConnection(ecInstancePtr, targetItemPtr1, connectionId)
               end if
               if (.not. success) then
                  goto 1234
               end if
               source_connection_created = .true.
            end if

         end block
      end if

      if (.not. source_connection_created) then
         block
            integer :: num_generic_source_items, idIdx
            integer, allocatable :: sourceItemIds(:)

            fileReaderPtr => ecFindFileReader(ecInstancePtr, fileReaderId)
            if (.not. associated(fileReaderPtr)) then
               call mess(LEVEL_ERROR, 'm_meteo::ec_addtimespacerelation: Cannot use generic source connection for quantity '''//trim(target_name)//'''; file reader is unavailable.')
               goto 1234
            end if

            num_generic_source_items = fileReaderPtr%nitems
            if (num_generic_source_items < 1) then
               call mess(LEVEL_ERROR, 'm_meteo::ec_addtimespacerelation: Cannot use generic source connection for quantity '''//trim(target_name)//'''; provider created no source items.')
               goto 1234
            end if
            if (.not. associated(targetItemPtr1)) then
               call mess(LEVEL_ERROR, 'm_meteo::ec_addtimespacerelation: Generic source connection for quantity '''//trim(target_name)//''' has no target item.')
               goto 1234
            end if

            if (associated(targetItemPtr2) .or. associated(targetItemPtr3) .or. associated(targetItemPtr4)) then
               call mess(LEVEL_ERROR, 'm_meteo::ec_addtimespacerelation: Generic source connection supports one target item only; quantity '''//trim(target_name)//''' requires special handling.')
               goto 1234
            end if

            ! Use the first provider item to identify the logical source quantity,
            ! then retain all matching items for nested source data.
            sourceItemName = fileReaderPtr%items(1)%ptr%quantityPtr%name
            sourceItemIds = ecFindItemsInFileReader(ecInstancePtr, fileReaderId, sourceItemName)
            if (size(sourceItemIds) == 0) then
               call mess(LEVEL_ERROR, 'm_meteo::ec_addtimespacerelation: Generic source connection found no matching source items for quantity '''//trim(target_name)//'''.')
               goto 1234
            end if

            success = .true.
            do idIdx = 1, size(sourceItemIds)
               sourceItemId = sourceItemIds(idIdx)
               success = ecAddConnectionSourceItem(ecInstancePtr, connectionId, sourceItemId)
               if (.not. success) exit
            end do
            if (success) then
               success = ecAddConnectionTargetItem(ecInstancePtr, connectionId, targetItemPtr1)
            end if
            if (success) then
               success = ecAddItemConnection(ecInstancePtr, targetItemPtr1, connectionId)
            end if
            if (.not. success) then
               call mess(LEVEL_ERROR, 'm_meteo::ec_addtimespacerelation: Generic source connection failed for quantity '''//trim(target_name)//'''.')
               goto 1234
            end if
            source_connection_created = .true.
         end block
      end if

      success = ecSetConnectionIndexWeights(ecInstancePtr, connectionId)

      if (target_name == 'nudge_salinity_temperature') then
         call ecConverterGetBbox(ecInstancePtr, SourceItemID, 0, col0, col1, row0, row1, ncols, nrows, issparse, Ndatasize)
         relcol = real(col1 - col0 + 1, kind=dp) / real(ncols, kind=dp)
         relrow = real(row1 - row0 + 1, kind=dp) / real(nrows, kind=dp)
         write (txt1, "('nudge_salinity_temperature: bounding box')")
         write (txt2, "('col0-col1 X row0-row1 = ', I0, '-', I0, ' X ', I0, '-', I0, ', ncols X nrows = ', I0, ' X ', I0)") col0, col1, row0, row1, ncols, nrows
         write (txt3, "('relcol X relrow = ', F4.2, ' X ', F4.2, ' = ', F4.2)") relcol, relrow, relcol * relrow
         call mess(LEVEL_INFO, trim(txt1)//' '//trim(txt2)//', '//trim(txt3))

         if (issparse == 1) then
            write (txt1, "('sparse: data size = ', I0, ', ncols X nrows = ', I0, ' X ', I0, ' = ', I0)") Ndatasize, ncols, nrows, ncols * nrows
            write (txt2, "('factor = ', F4.2)") real(Ndatasize, kind=dp) / real(Ncols * Nrows, kind=dp)
            call mess(LEVEL_INFO, trim(txt1)//' '//trim(txt2))
         end if
      end if

      if (present(tgt_item1) .and. associated(targetItemPtr1)) then
         tgt_item1 = targetItemPtr1
      end if

      ec_addtimespacerelation = .true.
      return

      ! Error handling.
1234  continue
      ec_addtimespacerelation = .false.
!     message = ecGetMessage()

      if (.not. quiet_) then
         ! TODO: AvD: I'd rather have a full message stack that will combine EC + meteo + dflowfm, and any caller may print any pending messages.
         ! For now: Print the EC message stack here, and leave the rest to the caller.
         ! TODO: RL: the message below is from m_meteo::message, whereas timespace::getmeteoerror() returns timespace::errormessage. So now this message here is lost/never printed at call site.
         message = dump_ec_message_stack(LEVEL_WARN, callback_msg)
         ! Leave this concluding message for the caller to print or not. (via getmeteoerror())
      end if
      message = 'm_meteo::ec_addtimespacerelation: Error while initializing '''//trim(name)//''' from file: '''//trim(filename)//''''
      if (present(forcingfile)) then
         message = trim(message)//' ('''//trim(forcingfile)//''')'
      end if

   end function ec_addtimespacerelation

   !> Pre-interpolate a scalar XYZ sample file into an EC field on the target points and derive the valid-sample mask.
   function prepare_sample_field(filename, ec_method, x, y, mask, sample_field_id, sample_mask, &
                                 target_location, averaging_input) result(success)
      use precision, only: dp
      use fm_external_forcings_data, only: NTRANSFORMCOEF
      use m_ec_field, only: ecFieldCreate1dArray
      use m_ec_interpolationsettings, only: iav, nummin, rcel, percentileminmax
      use m_ec_provider, only: ecInterpolateSampleFile
      use m_ec_support, only: ecSupportFindField
      use m_missing, only: dmiss, jins
      use m_polygon, only: npl, xpl, ypl, zpl
      use m_sferic, only: jsferic, jasfer3d
      use precision_basics, only: comparereal
      use timespace, only: sample_averaging_polygons
      use timespace_parameters, only: t_averaging_input

      character(len=*), intent(in) :: filename !< ASCII XYZ sample file path.
      integer, intent(in) :: ec_method !< EC spatial interpolation method.
      real(kind=dp), dimension(:), intent(in) :: x !< Target x-coordinates.
      real(kind=dp), dimension(:), intent(in) :: y !< Target y-coordinates.
      integer, dimension(:), intent(in) :: mask !< Target inclusion mask.
      integer, intent(out) :: sample_field_id !< Created EC field ID holding interpolated sample values.
      integer, dimension(:), allocatable, intent(out) :: sample_mask !< Target mask with uncovered sample points zeroed out.
      integer, optional, intent(in) :: target_location !< FM mesh location for averaging footprint geometry.
      type(t_averaging_input), optional, intent(in) :: averaging_input !< Averaging settings for sample forcing.
      logical :: success !< .true. if interpolation succeeded.

      type(tEcField), pointer :: sample_field
      real(kind=dp), dimension(NTRANSFORMCOEF) :: sample_coefficients
      real(kind=dp), dimension(:), allocatable :: selection_x, selection_y, selection_z
      real(kind=dp), dimension(:, :), allocatable :: polygon_x, polygon_y
      integer, dimension(:), allocatable :: vertex_counts
      integer :: ndx, i, iav_store, nummin_store
      real(kind=dp) :: rcel_store, percentileminmax_store

      success = .false.
      sample_field_id = ec_undef_int
      ndx = size(x)
      sample_mask = merge(1, 0, mask /= 0)

      if (ec_method == interpolate_averaging) then
         if (.not. present(target_location)) then
            call set_ec_message('Sample averaging requires the FM target location.')
            return
         end if
         iav_store = iav
         nummin_store = nummin
         rcel_store = rcel
         percentileminmax_store = percentileminmax
         if (present(averaging_input)) then
            iav = averaging_input%averaging_type
            nummin = averaging_input%num_min
            rcel = averaging_input%rel_size
            percentileminmax = averaging_input%percentile
         end if
         if (.not. sample_averaging_polygons(target_location, ndx, rcel, &
                                             polygon_x, polygon_y, vertex_counts, sample_mask)) then
            iav = iav_store
            nummin = nummin_store
            rcel = rcel_store
            percentileminmax = percentileminmax_store
            call set_ec_message('Sample averaging requires cell, link, or node geometry.')
            return
         end if
      end if

      sample_coefficients = dmiss
      allocate (selection_x(npl), selection_y(npl), selection_z(npl))
      if (npl > 0) then
         selection_x = xpl(1:npl)
         selection_y = ypl(1:npl)
         selection_z = zpl(1:npl)
      end if

      sample_field_id = ecCreateField(ecInstancePtr)
      if (.not. ecFieldCreate1dArray(ecInstancePtr, sample_field_id, ndx)) then
         if (ec_method == interpolate_averaging) then
            iav = iav_store
            nummin = nummin_store
            rcel = rcel_store
            percentileminmax = percentileminmax_store
         end if
         return
      end if

      sample_field => ecSupportFindField(ecInstancePtr, sample_field_id)
      success = ecInterpolateSampleFile(filename, ec_method, x, y, sample_field%arr1d, dmiss, jsferic, jasfer3d, &
                                        npl, jins, selection_x, selection_y, selection_z, sample_coefficients, &
                                        sample_mask, polygon_x, polygon_y, vertex_counts)
      if (ec_method == interpolate_averaging) then
         iav = iav_store
         nummin = nummin_store
         rcel = rcel_store
         percentileminmax = percentileminmax_store
      end if
      if (.not. success) then
         return
      end if

      sample_mask = mask
      do i = 1, ndx
         if (comparereal(sample_field%arr1d(i), dmiss) == 0) then
            sample_mask(i) = 0
         end if
      end do
   end function prepare_sample_field

   !> Create a constant memory-backed EC source item for a pre-interpolated sample field and wire it to target items.
   function connect_sample_source_to_targets(connection_id, element_set_id, sample_field_id, &
                                             target_item1, target_item2, target_item3, target_item4) result(success)
      use m_ec_quantity, only: ecQuantitySetTimeint

      integer, intent(in) :: connection_id !< EC connection ID.
      integer, intent(in) :: element_set_id !< Target element set ID shared with the pre-interpolated sample source item.
      integer, intent(in) :: sample_field_id !< EC field ID containing the pre-interpolated sample values.
      integer, pointer, intent(in) :: target_item1 !< Optional first target item ID.
      integer, pointer, intent(in) :: target_item2 !< Optional second target item ID.
      integer, pointer, intent(in) :: target_item3 !< Optional third target item ID.
      integer, pointer, intent(in) :: target_item4 !< Optional fourth target item ID.
      logical :: success !< .true. if the source item and target connections were registered.

      integer :: sample_quantity_id, source_item_id, i
      integer, dimension(4) :: sample_target_items

      success = .false.
      ! Samples are already on the target grid and do not need a file reader or time interpolation.
      sample_quantity_id = ecCreateQuantity(ecInstancePtr)
      if (.not. ecSetQuantity(ecInstancePtr, sample_quantity_id, name='samples_item', vectormax=1)) then
         return
      end if
      if (.not. ecQuantitySetTimeint(ecInstancePtr, sample_quantity_id, timeint_lin, constant=.true.)) then
         return
      end if

      source_item_id = ecCreateItem(ecInstancePtr)
      if (.not. ecSetItemRole(ecInstancePtr, source_item_id, itemType_source)) then
         return
      end if
      if (.not. ecSetItemType(ecInstancePtr, source_item_id, accessType_memory)) then
         return
      end if
      if (.not. ecSetItemQuantity(ecInstancePtr, source_item_id, sample_quantity_id)) then
         return
      end if
      if (.not. ecSetItemElementSet(ecInstancePtr, source_item_id, element_set_id)) then
         return
      end if
      if (.not. ecSetItemSourceT0Field(ecInstancePtr, source_item_id, sample_field_id)) then
         return
      end if
      if (.not. ecAddConnectionSourceItem(ecInstancePtr, connection_id, source_item_id)) then
         return
      end if

      sample_target_items = ec_undef_int
      if (associated(target_item1)) then
         sample_target_items(1) = target_item1
      end if
      if (associated(target_item2)) then
         sample_target_items(2) = target_item2
      end if
      if (associated(target_item3)) then
         sample_target_items(3) = target_item3
      end if
      if (associated(target_item4)) then
         sample_target_items(4) = target_item4
      end if
      do i = 1, size(sample_target_items)
         if (sample_target_items(i) == ec_undef_int) then
            cycle
         end if
         if (.not. ecAddConnectionTargetItem(ecInstancePtr, connection_id, sample_target_items(i))) then
            return
         end if
         if (.not. ecAddItemConnection(ecInstancePtr, sample_target_items(i), connection_id)) then
            return
         end if
      end do

      success = .true.
   end function connect_sample_source_to_targets

end submodule m_ec_addtimespacerelation
