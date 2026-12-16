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

module m_pillars
   use precision, only: dp
   use m_reapol, only: reapol
   use m_filez, only: oldfil      
   use m_polygon, only: npl, xpl, ypl, zpl, dzl
   use m_missing, only: dmiss
   implicit none(type, external)

   private

   public :: initialize_pillars
   public :: t_pillars
   public :: t_pillars_collection
   public :: pillars_collection
   public :: initialize_pillars_collection
   !
   public :: pillar_type
   public :: PILLAR_NONE
   public :: PILLAR_DELFT3D_FLOWNODE
   public :: PILLAR_VEGETATION_BAPTIST
   public :: PILLAR_DELFT3D_FLOWLINK
   public :: PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK

   public :: PILLAR_UNDEFINED

   integer :: pillar_type !< Switch for methods for computing bridge pillars
   integer, parameter :: PILLAR_NONE = 0 !< pillar_type not active
   integer, parameter :: PILLAR_DELFT3D_FLOWNODE = 1 !< pillar_type based on reduced surface area (top view)
   integer, parameter :: PILLAR_VEGETATION_BAPTIST = 2 !< pillar_type using vegetation approach of
   integer, parameter :: PILLAR_DELFT3D_FLOWLINK = 3 !< pillar_type based on reduced cross-sectional area (side view)
   integer, parameter :: PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK = 4 !< pillar_type based on reduced cross-sectional area (side view)
   real(kind=dp), parameter :: PILLAR_UNDEFINED = 1.0e30_dp !< undefined pillar value
   type t_pillars
      real(kind=dp), dimension(:), allocatable :: xcor !< x-coordinates of pillars
      real(kind=dp), dimension(:), allocatable :: ycor !< y-coordinates of pillars
      real(kind=dp), dimension(:), allocatable :: diameter !< pillar diameter
      real(kind=dp), dimension(:), allocatable :: cd !< Cd coefficient of pillars
   contains
      procedure, private :: initialize_array => initialize_pillars_real_array
      procedure, private :: initialize_scalar => initialize_pillars_real
      generic :: initialize => initialize_array, initialize_scalar
   end type t_pillars

   type t_pillars_collection
      type(t_pillars), dimension(:), allocatable :: pillars !< array of pillars
      integer :: pillar_type !< type of pillars in the collection
   contains
      procedure :: initialize => initialize_pillars_collection
   end type t_pillars_collection

   type(t_pillars_collection), pointer :: pillars_collection => null()

   interface initialize_pillars
      module procedure initialize_pillars_real_array
      module procedure initialize_pillars_real
   end interface initialize_pillars

contains

   subroutine initialize_pillars_collection(self, pillar_file, pillar_type)
      use string_module, only: strsplit
      character(len=200), dimension(:), allocatable :: fnames
      class(t_pillars_collection), intent(out) :: self
      character(len=*), intent(in) :: pillar_file
      integer, intent(in) :: pillar_type
      integer :: nfil
      integer :: ifil
      integer :: minp
      integer :: ipil
      integer :: pillar_count
      !
      self%pillar_type = pillar_type

      call strsplit(pillar_file, 1, fnames, 1)
      nfil = size(fnames)
      if (allocated(self%pillars)) then
         deallocate (self%pillars)
      end if
      call oldfil(minp, fnames(1))
      call reapol(minp, 0)
      do ifil = 2, nfil
         call oldfil(minp, fnames(ifil))
         call reapol(minp, 1)
      end do

      select case (pillar_type)
      case (PILLAR_DELFT3D_FLOWNODE_TO_FLOWLINK)
         pillar_count = 0
         do ipil = 1, npl
            if (zpl(ipil) == dmiss .and. dzl(ipil) == dmiss) then
               cycle
            end if
            pillar_count = pillar_count + 1
         end do
         allocate (self%pillars(pillar_count))
         pillar_count = 0
         do ipil = 1, npl
            if (zpl(ipil) == dmiss .and. dzl(ipil) == dmiss) then
               cycle
            end if
            pillar_count = pillar_count + 1
            call self%pillars(pillar_count)%initialize(xpl(ipil), ypl(ipil), zpl(ipil), dzl(ipil))
         end do
      case default
         allocate (self%pillars(1))
         call self%pillars(1)%initialize(npl, xpl, ypl, zpl, dzl)
      end select
      deallocate (fnames)

   end subroutine initialize_pillars_collection

   subroutine initialize_pillars_real_array(self, npil, xcor, ycor, diameter, cd)
      ! Parameters
      integer :: ipil
      class(t_pillars), intent(out) :: self
      integer, intent(in) :: npil
      real(kind=dp), dimension(:), intent(in) :: xcor, ycor, diameter, cd
      allocate (self%xcor(npil))
      allocate (self%ycor(npil))
      allocate (self%diameter(npil))
      allocate (self%cd(npil))
      self%xcor = dmiss
      self%ycor = dmiss
      self%diameter = dmiss
      self%cd = dmiss
      do ipil = 1, size(self%xcor)
         self%xcor(ipil) = xcor(ipil)
         self%ycor(ipil) = ycor(ipil)
         self%diameter(ipil) = diameter(ipil)
         self%cd(ipil) = cd(ipil)
      end do
   end subroutine initialize_pillars_real_array

   subroutine initialize_pillars_real(self, xcor, ycor, diameter, cd)
      class(t_pillars), intent(out) :: self
      real(kind=dp), intent(in) :: xcor, ycor, diameter, cd
      call initialize_pillars_real_array(self, 1, [xcor], [ycor], [diameter], [cd])
   end subroutine initialize_pillars_real

end module m_pillars
