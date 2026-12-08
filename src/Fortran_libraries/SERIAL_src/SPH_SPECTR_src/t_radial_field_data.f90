!> @file  t_radial_field_data.f90
!!      module t_radial_field_data
!!
!! @author  H. Matsui
!! @date Programmed in June, 2013
!
!> @brief Structure for field data IO
!!
!!@verbatim
!!      subroutine alloc_radial_field_name(r_field)
!!      subroutine append_radial_field_name(field_name, num_component,  &
!!     &                                    l_field, m_field, r_field)
!!      subroutine alloc_radial_field_data(r_field)
!!      subroutine dealloc_radial_field_name(r_field)
!!      subroutine dealloc_radial_field_data(r_field)
!!        character(len = kchara), intent(in) :: field_name
!!        integer(kind = kint), intent(in) :: num_component
!!        integer(kind = kint), intent(in) :: l_field, m_field
!!        type(radial_field_data), intent(inout) :: r_field
!!
!!      subroutine copy_radial_field_num(org_r_fld, new_r_fld)
!!      subroutine copy_radial_field_name(num, org_r_fld, new_fld_IO)
!!        type(radial_field_data), intent(in) :: org_r_fld
!!        type(radial_field_data), intent(inout) :: new_fld_IO
!!      subroutine check_radial_field_name(id_field, r_field)
!!        type(radial_field_data), intent(in) :: r_field
!!@endverbatim
!!
!
      module t_radial_field_data
!
      use m_precision
!
      implicit none
!
!
!>      file ID for field data IO
      integer(kind = kint), parameter :: id_r_fld_file = 15
!
!>      Structure for field data IO
      type radial_field_data
!>        file header for field data
!        character(len=kchara) :: file_prefix = "rst"
!>        file format flag for field data
!        integer(kind = kint) :: iflag_file_fmt =  0
!
!>        number of data points (numgrid_phys_IO)
        integer(kind = kint) :: nri_rfld
!>        number of field for IO (num_phys_data_IO)
        integer(kind = kint) :: nfld_rfld
!>        total number of component for IO (ntot_phys_data_IO)
        integer(kind = kint) :: ntot_rcomps
!>        end address of component for each field (istack_phys_comp_IO)
        integer(kind = kint), allocatable :: istack_rcomps(:)
!
!>        number of component for each field (num_rcomps)
        integer(kind = kint), allocatable :: num_rcomps(:)
!>        field name (phys_data_name_IO)
        character(len=kchara), allocatable :: rfld_name(:)
!>        degree of radial field name
        integer(kind = kint), allocatable :: l_rfld(:)
!>        order of radial field name
        integer(kind = kint), allocatable :: m_rfld(:)
!
!>        field data for IO  (r_fld(:,:))
        real(kind = kreal), allocatable :: r_fld(:,:)
      end type radial_field_data
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine alloc_radial_field_name(r_field)
!
      type(radial_field_data), intent(inout) :: r_field
!
!
      allocate(r_field%rfld_name(r_field%nfld_rfld))
      allocate(r_field%l_rfld(r_field%nfld_rfld))
      allocate(r_field%m_rfld(r_field%nfld_rfld))
      allocate(r_field%num_rcomps(r_field%nfld_rfld))
      allocate(r_field%istack_rcomps(0:r_field%nfld_rfld))

      if(r_field%nfld_rfld .gt. 0) then
        r_field%num_rcomps(1:r_field%nfld_rfld) = 0
        r_field%l_rfld(1:r_field%nfld_rfld) =     0
        r_field%m_rfld(1:r_field%nfld_rfld) =     0
      end if
      r_field%istack_rcomps(0:r_field%nfld_rfld) = -1
!
      end subroutine alloc_radial_field_name
!
! -------------------------------------------------------------------
!
      subroutine append_radial_field_name(field_name, num_component,    &
     &                                    l_field, m_field, r_field)
!
      character(len = kchara), intent(in) :: field_name
      integer(kind = kint), intent(in) :: num_component
      integer(kind = kint), intent(in) :: l_field, m_field
      type(radial_field_data), intent(inout) :: r_field
!
      type(radial_field_data) :: tmp_IO
!
!
      tmp_IO%nfld_rfld = r_field%nfld_rfld
      call alloc_radial_field_name(tmp_IO)
!
      call copy_radial_field_name(r_field%nfld_rfld, r_field, tmp_IO)
      call dealloc_radial_field_name(r_field)
!
      r_field%nfld_rfld = r_field%nfld_rfld + 1
      call alloc_radial_field_name(r_field)
      call copy_radial_field_name(tmp_IO%nfld_rfld, tmp_IO, r_field)
!
      r_field%rfld_name(r_field%nfld_rfld) =  field_name
      r_field%l_rfld(r_field%nfld_rfld) =     l_field
      r_field%m_rfld(r_field%nfld_rfld) =     m_field
      r_field%num_rcomps(r_field%nfld_rfld) = num_component
      r_field%istack_rcomps(r_field%nfld_rfld)                          &
     &       = r_field%istack_rcomps(r_field%nfld_rfld-1)               &
     &        + r_field%num_rcomps(r_field%nfld_rfld)
      r_field%ntot_rcomps = r_field%istack_rcomps(r_field%nfld_rfld)
!
      call dealloc_radial_field_name(tmp_IO)
!
      end subroutine append_radial_field_name
!
! -------------------------------------------------------------------
!
      subroutine alloc_radial_field_data(r_field)
!
      type(radial_field_data), intent(inout) :: r_field
!
!
      allocate(r_field%r_fld(r_field%nri_rfld, r_field%ntot_rcomps))
      if(r_field%nri_rfld .gt. 0) r_field%r_fld = 0.0d0
!
      end subroutine alloc_radial_field_data
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      subroutine dealloc_radial_field_name(r_field)
!
      type(radial_field_data), intent(inout) :: r_field
!
!
      if(allocated(r_field%num_rcomps)) then 
        deallocate(r_field%num_rcomps)
        deallocate(r_field%istack_rcomps)
        deallocate(r_field%rfld_name)
      end if
!
      end subroutine dealloc_radial_field_name
!
! -------------------------------------------------------------------
!
      subroutine dealloc_radial_field_data(r_field)
!
      type(radial_field_data), intent(inout) :: r_field
!
!
      if(allocated(r_field%r_fld)) deallocate(r_field%r_fld)
!
      end subroutine dealloc_radial_field_data
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      subroutine copy_radial_field_num(org_r_fld, new_r_fld)
!
      type(radial_field_data), intent(in) :: org_r_fld
      type(radial_field_data), intent(inout) :: new_r_fld
!
!
      new_r_fld%nri_rfld =    org_r_fld%nri_rfld
      new_r_fld%nfld_rfld =   org_r_fld%nfld_rfld
      new_r_fld%ntot_rcomps = org_r_fld%ntot_rcomps
!
      end subroutine copy_radial_field_num
!
! -------------------------------------------------------------------
!
      subroutine copy_radial_field_name(num, org_r_fld, new_r_fld)
!
      integer(kind = kint), intent(in) :: num
      type(radial_field_data), intent(in) :: org_r_fld
      type(radial_field_data), intent(inout) :: new_r_fld
!
!
      new_r_fld%istack_rcomps(0) = org_r_fld%istack_rcomps(0)
      if(num .le. 0) return
!
!$omp parallel workshare
      new_r_fld%rfld_name(1:num) =     org_r_fld%rfld_name(1:num)
      new_r_fld%num_rcomps(1:num) =    org_r_fld%num_rcomps(1:num)
      new_r_fld%l_rfld(1:num) =        org_r_fld%l_rfld(1:num)
      new_r_fld%m_rfld(1:num) =        org_r_fld%m_rfld(1:num)
      new_r_fld%istack_rcomps(1:num) = org_r_fld%istack_rcomps(1:num)
!$omp end parallel workshare
!
      end subroutine copy_radial_field_name
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      subroutine check_radial_field_name(id_field, r_field)
!
      integer(kind = kint), intent(in) :: id_field
      type(radial_field_data), intent(in) :: r_field
!
      integer(kind = kint) :: k
!
!
      write(id_field,*) 'r_field%nfld_rfld',  r_field%nfld_rfld
      write(id_field,*) 'r_field%num_rcomps', r_field%num_rcomps
      write(id_field,*) 'r_field%rfld_name'
      do k = 1, r_field%nfld_rfld
        write(id_field,*) k, trim(r_field%rfld_name(k)), '  ',          &
     &                   r_field%l_rfld(k), r_field%m_rfld(k)
      end do
!
      end subroutine check_radial_field_name
!
! -----------------------------------------------------------------------
!
      end module t_radial_field_data
