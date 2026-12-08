!> @file  cal_sph_extern_magnetic_fld.f90
!!      module cal_sph_extern_magnetic_fld
!!
!! @author  H. Matsui
!! @date Programmed in June, 2013
!
!> @brief Structure for field data IO
!!
!!@verbatim
!!      subroutine set_extern_B_to_rj_field(sph_rj, field, r_field,     &
!!     &                                    n_point, numdir, d_rj)
!!        type(sph_rj_grid), intent(in) :: sph_rj
!!        type(field_def), intent(in) :: field
!!        type(radial_field_data), intent(in) :: r_field
!!        integer(kind = kint), intent(in) :: n_point, numdir
!!        real(kind = kreal), intent(inout) :: d_rj(n_point, numdir)
!!
!!      subroutine cal_evolved_extern_B(time, omega, extern_B,          &
!!     &                                evo_extern_B)
!!        real(kind = kreal), intent(in) :: time
!!        real(kind = kreal), intent(in) :: omega
!!        type(radial_field_data), intent(in) :: extern_B
!!        type(radial_field_data), intent(inout) :: evo_extern_B
!!      subroutine cal_evolved_ext_dBdt(omega, extern_B, evo_dBdt)
!!        real(kind = kreal), intent(in) :: omega
!!        type(radial_field_data), intent(in) :: extern_B
!!        type(radial_field_data), intent(inout) :: evo_dBdt
!!@endverbatim
!!
!
      module cal_sph_extern_magnetic_fld
!
      use m_precision
!
      use t_field_labels
      use t_radial_field_data
!
      implicit none
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine set_extern_B_to_rj_field(sph_rj, field, r_field,       &
     &                                    n_point, numdir, d_rj)
!
      use t_spheric_rj_data
      use skip_comment_f
!
      type(sph_rj_grid), intent(in) :: sph_rj
      type(field_def), intent(in) :: field
      type(radial_field_data), intent(in) :: r_field
      integer(kind = kint), intent(in) :: n_point, numdir
!
      real(kind = kreal), intent(inout) :: d_rj(n_point, numdir)
!
      integer(kind = kint) :: i_fld, ist_fld, inod, k
      integer(kind = kint) :: l_gl, m_gl, j_local
!
!
      do i_fld = 1, r_field%nfld_rfld
        if(cmp_no_case(r_field%rfld_name(i_fld),                        &
     &                 field%name) .eqv. .FALSE.) cycle
!, 
        ist_fld = r_field%istack_rcomps(i_fld-1)
        l_gl =    r_field%l_rfld(i_fld)
        m_gl =    r_field%m_rfld(i_fld)
        j_local = find_local_sph_address(sph_rj, l_gl, m_gl)
        if(j_local .le. 0) cycle
!
!$omp parallel do private(k,inod)
        do k = 1, sph_rj%nidx_rj(1)
          inod = j_local + (k-1) * sph_rj%nidx_rj(2)
          d_rj(inod,1) = r_field%r_fld(k,ist_fld+1)
          d_rj(inod,2) = r_field%r_fld(k,ist_fld+2)
          d_rj(inod,3) = r_field%r_fld(k,ist_fld+3)
        end do
!$omp end parallel do
      end do
!
      end subroutine set_extern_B_to_rj_field
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      subroutine cal_evolved_extern_B(time, omega, extern_B,            &
     &                                evo_extern_B)
!
      real(kind = kreal), intent(in) :: time
      real(kind = kreal), intent(in) :: omega
      type(radial_field_data), intent(in) :: extern_B
!
      type(radial_field_data), intent(inout) :: evo_extern_B
!
      integer(kind = kint) :: lm1, ist1, ist2, k, m
      real(kind = kreal) :: cost, sint
!
!
!$omp parallel private(lm1,ist1,ist2,m,sint,cost)
      do lm1 = 1, extern_B%nfld_rfld / 2
        ist1 = extern_B%istack_rcomps(2*lm1-1)
        ist2 = extern_B%istack_rcomps(2*lm1  )
        m = abs(extern_B%m_rfld(2*lm1-1))
        cost = cos(dble(m) * omega * time)
        sint = sin(dble(m) * omega * time)
!$omp do private(k)
        do k = 1, extern_B%nri_rfld
          evo_extern_B%r_fld(k,ist1+1)                                  &
     &         =  extern_B%r_fld(k,ist1+1) * cost                       &
     &          + extern_B%r_fld(k,ist2+1) * sint
          evo_extern_B%r_fld(k,ist1+2)                                  &
     &         =  extern_B%r_fld(k,ist1+2) * cost                       &
     &          + extern_B%r_fld(k,ist2+2) * sint
          evo_extern_B%r_fld(k,ist1+3)                                  &
     &         =  extern_B%r_fld(k,ist1+3) * cost                       &
     &          + extern_B%r_fld(k,ist2+3) * sint
!
          evo_extern_B%r_fld(k,ist2+1)                                  &
     &         = -extern_B%r_fld(k,ist1+1) * sint                       &
     &          + extern_B%r_fld(k,ist2+1) * cost
          evo_extern_B%r_fld(k,ist2+2)                                  &
     &         = -extern_B%r_fld(k,ist1+2) * sint                       &
     &          + extern_B%r_fld(k,ist2+2) * cost
          evo_extern_B%r_fld(k,ist2+3)                                  &
     &         = -extern_B%r_fld(k,ist1+3) * sint                       &
     &          + extern_B%r_fld(k,ist2+3) * cost
        end do
!$omp end do nowait
      end do
!$omp end parallel
!
      end subroutine cal_evolved_extern_B
!
! -------------------------------------------------------------------
!
      subroutine cal_evolved_ext_dBdt(omega, evo_extern_B, evo_dBdt)
!
      real(kind = kreal), intent(in) :: omega
      type(radial_field_data), intent(in) :: evo_extern_B
!
      type(radial_field_data), intent(inout) :: evo_dBdt
!
      integer(kind = kint) :: lm1, ist1, ist2, k, m
      real(kind = kreal) :: coef
!
!$omp parallel private(lm1,ist1,ist2,m,coef)
      do lm1 = 1, evo_extern_B%nfld_rfld / 2
        ist1 = evo_extern_B%istack_rcomps(2*lm1-1)
        ist2 = evo_extern_B%istack_rcomps(2*lm1  )
        m = abs(evo_extern_B%m_rfld(2*lm1-1))
        coef = dble(m) * omega
!$omp do private(k)
        do k = 1, evo_extern_B%nri_rfld
          evo_dBdt%r_fld(k,ist1+1)                                      &
     &       = coef * evo_extern_B%r_fld(k,ist2+1) 
          evo_dBdt%r_fld(k,ist1+2)                                      &
     &       = coef * evo_extern_B%r_fld(k,ist2+2) 
          evo_dBdt%r_fld(k,ist1+3)                                      &
     &       = coef * evo_extern_B%r_fld(k,ist2+3) 
!
          evo_dBdt%r_fld(k,ist2+1)                                      &
     &       = -coef * evo_extern_B%r_fld(k,ist1+1) 
          evo_dBdt%r_fld(k,ist2+2)                                      &
     &       = -coef * evo_extern_B%r_fld(k,ist1+2) 
          evo_dBdt%r_fld(k,ist2+3)                                      &
     &       = -coef * evo_extern_B%r_fld(k,ist1+3) 
        end do
!$omp end do nowait
      end do
!$omp end parallel
!
      end subroutine cal_evolved_ext_dBdt
!
! -------------------------------------------------------------------
!
      end module cal_sph_extern_magnetic_fld
