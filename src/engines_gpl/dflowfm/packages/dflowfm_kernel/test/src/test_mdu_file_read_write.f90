!!  Copyright (C)  Stichting Deltares, 2012-2025.
!!
!!  This program is free software: you can redistribute it and/or modify
!!  it under the terms of the GNU General Public License version 3,
!!  as published by the Free Software Foundation.
!!
!!  This program is distributed in the hope that it will be useful,
!!  but WITHOUT ANY WARRANTY; without even the implied warranty of
!!  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
!!  GNU General Public License for more details.
!!
!!  You should have received a copy of the GNU General Public License
!!  along with this program. If not, see <http://www.gnu.org/licenses/>.
!!
!!  contact: delft3d.support@deltares.nl
!!  Stichting Deltares
!!  P.O. Box 177
!!  2600 MH Delft, The Netherlands
!!
!!  All indications and logos of, and references to registered trademarks
!!  of Stichting Deltares remain the property of Stichting Deltares. All
!!  rights reserved.
module test_mdu_file_read_write
   use m_message_helpers, only: t_abort_threshold_guard
   use precision
   use assertions_gtest
   use messagehandling, only: LEVEL_FATAL
   implicit none

contains

   !$gtest
   !> Tests if a mdu file can succesfully be read, written, and re-read. Also checks if the obsfile and crsfile is unchanged after read-write-read cycle
   subroutine test_mdu_read_write_read() bind(C)
      use messagehandling, only: LEVEL_INFO, LEVEL_WARN, LEVEL_ERROR, msgbuf, mess
      use unstruc_model, only: readMDUFile, md_obsfile, writeMDUFile, md_crsfile
      use dfm_error, only: DFM_NOERR
      use m_partitioninfo, only: jampi
      use ifport, only: CHANGEDIRQQ
      use m_resetfullflowmodel, only: resetFullFlowModel

      type(t_abort_threshold_guard) :: abort_threshold
      character(len=1024) :: tm_md_obsfile
      character(len=1024) :: tm_md_crsfile
      character(len=256) :: output_file
      integer :: ierr

      jampi = 0

      tm_md_obsfile = ''
      tm_md_crsfile = ''
      output_file = 'test_output.mdu'

      call resetFullFlowModel()

      if (.not. f90_assert_true(CHANGEDIRQQ('MDUversion'), 'Cannot enter MDUversion')) then
         return
      end if
      call abort_threshold%set(LEVEL_FATAL)
      call readMDUFile('stretch_example.mdu', ierr)
      if (.not. f90_assert_eq(ierr, DFM_NOERR, 'Error when reading MDU file.')) then
         call f90_expect_true(CHANGEDIRQQ('..'), 'Cannot restore working directory')
         return
      end if

      tm_md_obsfile = md_obsfile
      tm_md_crsfile = md_crsfile

      call f90_expect_gt(len_trim(tm_md_crsfile), 255, 'md_crsfile is maybe truncated.')

      call writeMDUFile(output_file, ierr)
      if (.not. f90_assert_eq(ierr, DFM_NOERR, 'Error when writing MDU file.')) then
         call f90_expect_true(CHANGEDIRQQ('..'), 'Cannot restore working directory')
         return
      end if

      call resetFullFlowModel()
      call readMDUFile('test_output.mdu', ierr)
      if (.not. f90_assert_eq(ierr, DFM_NOERR, 'Error when re-reading MDU file.')) then
         call f90_expect_true(CHANGEDIRQQ('..'), 'Cannot restore working directory')
         return
      end if

      call f90_expect_streq(trim(md_obsfile), trim(tm_md_obsfile), 'Difference in md_obsfile after read-write-read cycle.')
      call f90_expect_streq(trim(md_crsfile), trim(tm_md_crsfile), 'Difference in md_crsfile after read-write-read cycle.')
      call f90_expect_true(CHANGEDIRQQ('..'), 'Cannot restore working directory')

   end subroutine test_mdu_read_write_read

   !$gtest
   subroutine test_mdu_fileversion_model() bind(C)
      use unstruc_model, only: readMDUFile
      use dfm_error, only: DFM_NOERR
      use m_partitioninfo, only: jampi
      use ifport, only: CHANGEDIRQQ
      use m_resetfullflowmodel, only: resetFullFlowModel

      type(t_abort_threshold_guard) :: abort_threshold
      integer :: ierr

      jampi = 0

      call resetFullFlowModel()

      if (.not. f90_assert_true(CHANGEDIRQQ('MDUversion'), 'Cannot enter MDUversion')) then
         return
      end if
      ! read MDU
      call abort_threshold%set(LEVEL_FATAL)
      call readMDUFile('old_model.mdu', ierr)
      call f90_expect_true(CHANGEDIRQQ('..'), 'Cannot restore working directory')

      call f90_expect_eq(ierr, DFM_NOERR, 'Error when reading old MDU file version with [model] block.')

   end subroutine test_mdu_fileversion_model

   !$gtest
   subroutine test_mdu_fileversion_general() bind(C)
      use unstruc_model, only: readMDUFile
      use dfm_error, only: DFM_NOERR
      use m_partitioninfo, only: jampi
      use ifport, only: CHANGEDIRQQ
      use m_resetfullflowmodel, only: resetFullFlowModel

      type(t_abort_threshold_guard) :: abort_threshold
      integer :: ierr

      jampi = 0

      call resetFullFlowModel()

      if (.not. f90_assert_true(CHANGEDIRQQ("MDUversion"), 'Cannot enter MDUversion')) then
         return
      end if
      ! read MDU
      call abort_threshold%set(LEVEL_FATAL)
      call readMDUFile('new_general.mdu', ierr)
      call f90_expect_true(CHANGEDIRQQ(".."), 'Cannot restore working directory')

      call f90_expect_eq(ierr, DFM_NOERR, 'Error when reading new MDU file version with [General] block.')

   end subroutine test_mdu_fileversion_general

   !$gtest
   subroutine test_read_stretch_coef() bind(C)
      use unstruc_model, only: readMDUFile
      use dfm_error, only: DFM_NOERR
      use m_partitioninfo, only: jampi
      use ifport, only: CHANGEDIRQQ
      use m_resetfullflowmodel, only: resetFullFlowModel
      use m_flow, only: laycof
      use precision, only: dp

      type(t_abort_threshold_guard) :: abort_threshold
      integer :: ierr
      real(kind=hp) :: sumlaycof

      jampi = 0

      call resetFullFlowModel()

      if (.not. f90_assert_true(CHANGEDIRQQ("MDUversion"), 'Cannot enter MDUversion')) then
         return
      end if
      call abort_threshold%set(LEVEL_FATAL)
      call readMDUFile('stretch_example.mdu', ierr)
      call f90_expect_true(CHANGEDIRQQ(".."), 'Cannot restore working directory')

      if (.not. f90_assert_eq(ierr, DFM_NOERR, 'Error when reading MDU file with stretch coeff.')) then
         return
      end if
      if (.not. f90_assert_true(allocated(laycof), "Stretch coefficients must be allocated")) then
         return
      end if
      call f90_expect_eq(size(laycof), 18, "Difference in dimension of laycof")
      sumlaycof = sum(laycof)
      call f90_expect_near(sumlaycof, 100.0_dp, 1e-12_dp, "Difference in sum of laycof for all layers")

   end subroutine test_read_stretch_coef

   !$gtest
   subroutine test_restart_smoothing_start_required() bind(C)
      use unstruc_model, only: readMDUFile
      use dfm_error, only: DFM_NOERR
      use m_partitioninfo, only: jampi
      use m_resetfullflowmodel, only: resetFullFlowModel
      use m_flowtimes, only: tstart_tlfsmo_user
      use m_file_helpers, only: create_file
      use messagehandling, only: getMaxErrorLevel, resetMaxErrorLevel, LEVEL_ERROR

      character(len=*), parameter :: filename = 'test_restart_smoothing.mdu'
      type(t_abort_threshold_guard) :: abort_threshold
      character(len=80), dimension(8) :: lines
      integer :: i, ierr, unit

      jampi = 0
      call abort_threshold%set(LEVEL_FATAL)
      do i = 1, 9
         call resetFullFlowModel()
         call resetMaxErrorLevel()
         lines = [character(len=80) :: &
                  '[General]', 'fileVersion = 1.09', 'program = D-Flow FM', '[Numerics]', &
                  'tlfSmo = 3600', '[Time]', 'tStart = 7200', '']
         select case (i)
         case (2)
            lines(5) = 'tlfSmo = 0'
         case (3)
            lines(8) = 'tStartTlfSmo = 0'
         case (4)
            lines(8) = 'startDateTimeTlfSmo = 20010101010000'
         case (5)
            lines(8) = 'startDateTimeTlfSmo = invalid'
         case (6)
            lines(8) = 'startDateTimeTlfSmo = '
         case (8)
            lines(8) = 'tStartTlfSmo = '
         case (9)
            lines(8) = 'tStartTlfSmo = invalid'
         end select
         call create_file(filename, lines)
         if (i /= 7) then
            open (newunit=unit, file=filename, status='old', position='append', action='write')
            write (unit, '(a)') '[Restart]', 'restartFile = restart_rst.nc'
            close (unit)
         end if

         call readMDUFile(filename, ierr)
         if (i == 1 .or. i == 5 .or. i == 6 .or. i == 8 .or. i == 9) then
            call f90_expect_eq(ierr, -1, 'Restart smoothing without a valid start must fail')
            call f90_expect_true(getMaxErrorLevel() >= LEVEL_ERROR, 'Missing smoothing start must produce an error')
         else
            call f90_expect_eq(ierr, DFM_NOERR, 'Valid smoothing settings must be accepted')
            if (i == 3) then
               call f90_expect_near(tstart_tlfsmo_user, 0.0_dp, 1.0e-12_dp, 'Explicit numeric start')
            else if (i == 4) then
               call f90_expect_near(tstart_tlfsmo_user, 3600.0_dp, 1.0e-12_dp, 'Explicit datetime start')
            end if
         end if
      end do
      open (newunit=unit, file=filename, status='old')
      close (unit, status='delete')
   end subroutine test_restart_smoothing_start_required

end module test_mdu_file_read_write
