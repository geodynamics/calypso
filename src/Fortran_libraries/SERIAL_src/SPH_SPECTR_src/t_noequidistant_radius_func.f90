!>@file   t_noequidistant_radius_func.f90
!!@brief  module t_noequidistant_radius_func
!!
!!@author H. Matsui
!!@date Programmed in June., 1994
!!@date Modified in Apr., 2009
!
!!@brief  Radial drid spacing for non-equidistance grid
!!
!!@verbatim
!!      subroutine alloc_noequi_radius_func(nri, dr_func)
!!      subroutine dealloc_noequi_radius_func(dr_func)
!!        integer(kind = kint), intent(in) :: nri
!!        type(noequi_radius_func), intent(inout) :: dr_func
!!      subroutine check_radial_func_rj(nri, radius_1d_rj_r, dr_func)
!!        integer(kind = kint), intent(in) :: nri
!!        real(kind = kreal), intent(in) :: radius_1d_rj_r(nri)
!!        type(noequi_radius_func), intent(in) :: dr_func
!!*
!!***********************************************************************
!!
!!    delta r for eqidistance grid
!!*        dr_func%dr_1d_rj(kr) = r(kr+1) - r(kr)
!!*
!!***********************************************************************
!!*
!!***********************************************************************
!!
!!    delta r for non_eqidistance grid
!!*        dr_func%dr_1d_rj(kr,0) = r(kr+1) - r(kr)
!!*
!!***********************************************************************
!!@endverbatim
!
      module t_noequidistant_radius_func
!
      use m_precision
!
      use m_constants
      use m_machine_parameter
!
      implicit none
!
      type noequi_radius_func
!>      1d @f$ \Delta r @f$ for @f$ f(r,j) @f$
!!@n@see  set_radius_func_cheby or set_radius_func_cheby
        real(kind = kreal), allocatable :: dr_1d_rj(:)
      end type noequi_radius_func
!
!  -------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine alloc_noequi_radius_func(nri, dr_func)
!
      integer(kind = kint), intent(in) :: nri
      type(noequi_radius_func), intent(inout) :: dr_func
!
!
      allocate(dr_func%dr_1d_rj(nri))
      if(nri .gt. 0) dr_func%dr_1d_rj(1:nri) = 0.0d0
!
      end subroutine alloc_noequi_radius_func
!
! ----------------------------------------------------------------------
!
      subroutine dealloc_noequi_radius_func(dr_func)
!
      type(noequi_radius_func), intent(inout) :: dr_func
!
      deallocate(dr_func%dr_1d_rj)
!
      end subroutine dealloc_noequi_radius_func
!
! ----------------------------------------------------------------------
!
      subroutine check_radial_func_rj(nri, radius_1d_rj_r, dr_func)
!
      integer(kind = kint), intent(in) :: nri
      real(kind = kreal), intent(in) :: radius_1d_rj_r(nri)
      type(noequi_radius_func), intent(in) :: dr_func
!
      integer(kind = kint) :: k
!
!
      write(*,*) 'k, r, dr_func%dr_1d_rj'
      do k = 1, nri
        write(*,'(i16, 1p4e20.12)') k, radius_1d_rj_r(k),               &
     &                             dr_func%dr_1d_rj(k)
      end do
!
      end subroutine check_radial_func_rj
!
! -----------------------------------------------------------------------
!
      end module t_noequidistant_radius_func
