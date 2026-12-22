!> @file  bcast_radial_field.f90
!!      module bcast_radial_field
!!
!! @author  H. Matsui
!! @date Programmed in June, 2013
!
!> @brief Broadcast read radial field data from file
!!
!!@verbatim
!!      subroutine s_bcast_radial_field(i_root, r_field)
!!        integer, intent(in) :: i_root
!!        type(radial_field_data), intent(inout) :: r_field
!!@endverbatim
      module bcast_radial_field
!
      use m_precision
!
      implicit none
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine s_bcast_radial_field(i_root, r_field)
!
      use t_radial_field_data
      use calypso_mpi_char
      use calypso_mpi_int
      use calypso_mpi_real
!
      integer, intent(in) :: i_root
      type(radial_field_data), intent(inout) :: r_field
!
      integer(kind = kint) :: num_field, nri_rfld
      integer(kind = kint_gl) :: len8
!
!
      num_field = r_field%nfld_rfld
      nri_rfld =  r_field%nri_rfld
      call calypso_mpi_bcast_one_int(nri_rfld,    i_root)
      call calypso_mpi_bcast_one_int(num_field,   i_root)
      call calypso_mpi_bcast_one_int(r_field%ntot_rcomps, i_root)
!
      if(my_rank .ne. i_root) then
        call alloc_radial_field_name(num_field, r_field)
        call alloc_radial_field_data(nri_rfld,  r_field)
      end if
!
      len8 = r_field%nfld_rfld + 1
      call calypso_mpi_bcast_int(r_field%istack_rcomps, len8, i_root)
!
      if(r_field%nfld_rfld .gt. 0) then
        len8 = r_field%nfld_rfld
        call calypso_mpi_bcast_int(r_field%num_rcomps, len8, i_root)
        call calypso_mpi_bcast_int(r_field%l_rfld,     len8, i_root)
        call calypso_mpi_bcast_int(r_field%m_rfld,     len8, i_root)
!
        len8 = kchara * len8
        call calypso_mpi_bcast_character(r_field%rfld_name,             &
     &                                   len8, i_root)
      end if
!
      len8 = r_field%nri_rfld * r_field%ntot_rcomps
      call calypso_mpi_bcast_real(r_field%r_fld, len8, i_root)
!
      end subroutine s_bcast_radial_field
!
! -------------------------------------------------------------------
!
      end module bcast_radial_field
