!> @file  cal_sph_buoyancy_flux.f90
!!      module cal_sph_buoyancy_flux
!!
!! @author  H. Matsui
!! @date Programmed in Oct., 2009
!! @n    Modified in Apr., 2013
!
!> @brief Evaluate energy fluxes for MHD dynamo in physical space
!!
!!@verbatim
!!      subroutine sph_radial_buoyancy_flux_rtp(i_order_radial_g,       &
!!     &          nnod_rtp, nidx_rtp, radius, coef, scalar, vr, prod)
!!      subroutine sph_radial_buoyancy_flux_prt(i_order_radial_g,       &
!!     &          nnod_rtp, nidx_rtp, radius, coef, scalar, vr, prod)
!!        integer(kind = kint), intent(in) :: i_order_radial_g
!!        integer(kind = kint), intent(in) :: nnod_rtp
!!        integer(kind = kint), intent(in) :: nidx_rtp(3)
!!        real(kind=kreal), intent(in) :: coef
!!        real(kind=kreal), intent(in) :: scalar(nnod_rtp), vr(nnod_rtp)
!!        real(kind=kreal), intent(in) :: radius(nidx_rtp(1))
!!        real(kind=kreal), intent(inout) :: prod(nnod_rtp)
!!
!!      subroutine pole_sph_radial_buoyancy_flux                        &
!!     &         (i_order_radial_g, nnod_pole, nidx_rtp_r, radius,      &
!!     &          coef, t_pole, v_pole, d_pole)
!!        integer(kind = kint), intent(in) :: i_order_radial_g
!!        integer(kind = kint), intent(in) :: nnod_pole
!!        integer(kind = kint), intent(in) :: nidx_rtp_r
!!        real(kind=kreal), intent(in) :: radius(nidx_rtp_r)
!!        real(kind = kreal), intent(in) :: coef
!!        real(kind = kreal), intent(in) :: t_pole(nnod_pole)
!!        real(kind = kreal), intent(in) :: v_pole(nnod_pole,3)
!!        real(kind = kreal), intent(inout) :: d_pole(nnod_pole)
!!@endverbatim
!
      module cal_sph_buoyancy_flux
!
      use m_precision
      use m_constants
      use m_machine_parameter
!
      implicit  none
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sph_radial_buoyancy_flux_rtp(i_order_radial_g,         &
     &          nnod_rtp, nidx_rtp, radius, coef, scalar, vr, prod)
!
      integer(kind = kint), intent(in) :: i_order_radial_g
      integer(kind = kint), intent(in) :: nnod_rtp
      integer(kind = kint), intent(in) :: nidx_rtp(3)
      real(kind=kreal), intent(in) :: coef
      real(kind=kreal), intent(in) :: scalar(nnod_rtp), vr(nnod_rtp)
      real(kind=kreal), intent(in) :: radius(nidx_rtp(1))
!
      real(kind=kreal), intent(inout) :: prod(nnod_rtp)
!
      integer (kind=kint) :: ml, ist
!
!
!$omp parallel do private(ml,ist)
      do ml = 1, nidx_rtp(2)*nidx_rtp(3)
        ist = (ml-1) * nidx_rtp(1)
        prod(ist+1:ist+nidx_rtp(1))                                     &
     &      = scalar(ist+1:ist+nidx_rtp(1)) * vr(ist+1:ist+nidx_rtp(1)) &
     &       * coef * radius(1:nidx_rtp(1))**i_order_radial_g
      end do
!$omp end parallel do
!
      end subroutine sph_radial_buoyancy_flux_rtp
!
!-----------------------------------------------------------------------
!
      subroutine sph_radial_buoyancy_flux_prt(i_order_radial_g,         &
     &          nnod_rtp, nidx_rtp, radius, coef, scalar, vr, prod)
!
      integer(kind = kint), intent(in) :: i_order_radial_g
      integer(kind = kint), intent(in) :: nnod_rtp
      integer(kind = kint), intent(in) :: nidx_rtp(3)
      real(kind=kreal), intent(in) :: coef
      real(kind=kreal), intent(in) :: scalar(nnod_rtp), vr(nnod_rtp)
      real(kind=kreal), intent(in) :: radius(nidx_rtp(1))
!
      real(kind=kreal), intent(inout) :: prod(nnod_rtp)
!
      integer (kind=kint) :: ist, k, l
!
!
!$omp parallel private(l,k,ist)
      do l = 1, nidx_rtp(2)
        do k = 1, nidx_rtp(1)
          ist = (k-1) * nidx_rtp(3)                                     &
     &         + (l-1) * nidx_rtp(3) * nidx_rtp(1)
!$omp workshare
          prod(ist+1:ist+nidx_rtp(3))                                   &
     &      = scalar(ist+1:ist+nidx_rtp(3)) * vr(ist+1:ist+nidx_rtp(3)) &
     &       * coef * radius(k)**i_order_radial_g
!$omp end workshare nowait
        end do
      end do
!$omp end parallel
!
      end subroutine sph_radial_buoyancy_flux_prt
!
!-----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine pole_sph_radial_buoyancy_flux                          &
     &         (i_order_radial_g, nnod_pole, nidx_rtp_r, radius,        &
     &          coef, t_pole, v_pole, d_pole)
!
      integer(kind = kint), intent(in) :: i_order_radial_g
      integer(kind = kint), intent(in) :: nnod_pole
      integer(kind = kint), intent(in) :: nidx_rtp_r
      real(kind=kreal), intent(in) :: radius(nidx_rtp_r)
!
      real(kind = kreal), intent(in) :: coef
      real(kind = kreal), intent(in) :: t_pole(nnod_pole)
      real(kind = kreal), intent(in) :: v_pole(nnod_pole,3)
!
      real(kind = kreal), intent(inout) :: d_pole(nnod_pole)
!
      integer(kind = kint) :: kr, ks
!
!
!  field for north pole (kr) and south pole (ks)
!$omp parallel do private(kr,ks)
      do kr = 1, nidx_rtp_r
        ks = kr + nidx_rtp_r
        d_pole(kr) =  coef*t_pole(kr) * v_pole(kr,3)                    &
     &              * radius(kr)**i_order_radial_g
        d_pole(ks) = -coef*t_pole(ks) * v_pole(ks,3)                    &
     &              * radius(kr)**i_order_radial_g
      end do
!$omp end parallel do
!
!  At centre
      if(nnod_pole .le. (2*nidx_rtp_r)) return
      d_pole(2*nidx_rtp_r+1) = zero
!
      end subroutine pole_sph_radial_buoyancy_flux
!
! -----------------------------------------------------------------------
!
      end module cal_sph_buoyancy_flux
