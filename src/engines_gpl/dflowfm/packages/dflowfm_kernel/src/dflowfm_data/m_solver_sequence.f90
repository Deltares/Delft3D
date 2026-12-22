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
!  Delft3D is distributed in the hope that it will be useful,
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

!> Interface for reading and switching a sequence of flow solvers.
module m_solver_sequence
   implicit none(type, external)
   private

   public :: read_solver_sequence, check_sequence_solver_new_period
   public :: switch_sequence_solver, load_sequence_restart, conditional_load_sequence_restart

   interface
      !> Read the sequence file selected by FLOW_SOLVER_SEQUENCE.
      module subroutine read_solver_sequence(filename, istat)
         character(len=*), intent(in) :: filename !< Name of the sequence file.
         integer, intent(out) :: istat !< Error status, DFM_NOERR if successful.
      end subroutine read_solver_sequence

      !> Switch solver and load a restart when a new period begins.
      module subroutine check_sequence_solver_new_period(iresult)
         integer, intent(out) :: iresult !< Error status, DFM_NOERR if successful.
      end subroutine check_sequence_solver_new_period

      !> Select the flow solver for a sequence period.
      module function switch_sequence_solver(solver_period) result(flow_solver)
         integer, intent(inout) :: solver_period !< Selected period, limited to the last period.
         integer :: flow_solver !< Selected flow solver.
      end function switch_sequence_solver

      !> Load the current period's restart, if one is specified.
      module subroutine load_sequence_restart(iresult, restart_read)
         integer, intent(out) :: iresult !< Error status, DFM_NOERR if successful.
         logical, intent(inout) :: restart_read !< Indicates if a restart has been read.
      end subroutine load_sequence_restart

      !> Load the current period's restart if the sequence solver starts at this time.
      module subroutine conditional_load_sequence_restart(iresult, restart_read)
         integer, intent(out) :: iresult !< Indicates if an error occurred.
         logical, intent(inout) :: restart_read !< Indicates if a restart has been read.
      end subroutine conditional_load_sequence_restart
   end interface
end module m_solver_sequence
