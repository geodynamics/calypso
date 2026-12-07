!> @file  t_radial_field_data_IO.f90
!!      module t_radial_field_data_IO
!!
!! @author  H. Matsui
!! @date Programmed in June, 2013
!
!> @brief Structure for field data IO
!!
!!@verbatim
!!      subroutine alloc_radial_fld_name_IO(r_fld_IO)
!!      subroutine append_radial_fld_name_IO(field_name, num_component, &
!!     &                                     l_field, m_field, r_fld_IO)
!!        character(len = kchara), intent(in) :: field_name
!!        integer(kind = kint), intent(in) :: num_component
!!        integer(kind = kint), intent(in) :: l_field, m_field
!!        type(radial_field_IO), intent(inout) :: r_fld_IO
!!      subroutine alloc_radial_fld_data_IO(r_fld_IO)
!!      subroutine alloc_merged_radial_fld_stack(num_pe, r_fld_IO)
!!        type(radial_field_IO), intent(inout) :: r_fld_IO
!!
!!      subroutine dealloc_radial_field_IO(r_fld_IO)
!!      subroutine dealloc_radial_fld_name_IO(r_fld_IO)
!!      subroutine dealloc_radial_fld_data_IO(r_fld_IO)
!!
!!      subroutine cal_istack_radial_fld_comp_IO(r_fld_IO)
!!
!!      subroutine copy_radial_phys_name_IO(num, org_fld_IO, new_fld_IO)
!!        type(radial_field_IO), intent(in) :: org_fld_IO
!!        type(radial_field_IO), intent(inout) :: new_fld_IO
!!      subroutine check_radial_fld_name_4_IO(id_field, r_fld_IO)
!!        type(radial_field_IO), intent(in) :: r_fld_IO
!!@endverbatim
!!
!
      module t_radial_field_data_IO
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
      type radial_field_IO
!>        file header for field data
!        character(len=kchara) :: file_prefix = "rst"
!>        file format flag for field data
!        integer(kind = kint) :: iflag_file_fmt =  0
!
!>        number of data points (numgrid_phys_IO)
        integer(kind = kint) :: nri_IO
!>        number of field for IO (num_phys_data_IO)
        integer(kind = kint) :: num_r_fld_IO
!>        total number of component for IO (ntot_phys_data_IO)
        integer(kind = kint) :: ntot_r_comp_IO
!>        end address of component for each field (istack_phys_comp_IO)
        integer(kind = kint), allocatable :: istack_r_comp_IO(:)
!
!>        number of component for each field (num_r_comp_IO)
        integer(kind = kint), allocatable :: num_r_comp_IO(:)
!>        field name (phys_data_name_IO)
        character(len=kchara), allocatable :: radial_fld_name(:)
!>        degree of radial field name
        integer(kind = kint), allocatable :: l_radial_field(:)
!>        order of radial field name
        integer(kind = kint), allocatable :: m_radial_field(:)
!
!>        field data for IO  (radial_fld_IO(:,:))
        real(kind = kreal), allocatable :: radial_fld_IO(:,:)
      end type radial_field_IO
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine alloc_radial_fld_name_IO(r_fld_IO)
!
      type(radial_field_IO), intent(inout) :: r_fld_IO
!
!
      allocate(r_fld_IO%num_r_comp_IO(r_fld_IO%num_r_fld_IO))
      allocate(r_fld_IO%istack_r_comp_IO(0:r_fld_IO%num_r_fld_IO))
      allocate(r_fld_IO%radial_fld_name(r_fld_IO%num_r_fld_IO))
      allocate(r_fld_IO%l_radial_field(r_fld_IO%num_r_fld_IO))
      allocate(r_fld_IO%m_radial_field(r_fld_IO%num_r_fld_IO))

      if(r_fld_IO%num_r_fld_IO .gt. 0) then
        r_fld_IO%num_r_comp_IO(1:r_fld_IO%num_r_fld_IO) = 0
        r_fld_IO%l_radial_field(1:r_fld_IO%num_r_fld_IO) = 0
        r_fld_IO%l_radial_field(1:r_fld_IO%num_r_fld_IO) = 0
      end if
      r_fld_IO%istack_r_comp_IO(0:r_fld_IO%num_r_fld_IO) = -1
!
      end subroutine alloc_radial_fld_name_IO
!
! -------------------------------------------------------------------
!
      subroutine append_radial_fld_name_IO(field_name, num_component,   &
     &                                     l_field, m_field, r_fld_IO)
!
      character(len = kchara), intent(in) :: field_name
      integer(kind = kint), intent(in) :: num_component
      integer(kind = kint), intent(in) :: l_field, m_field
      type(radial_field_IO), intent(inout) :: r_fld_IO
!
      type(radial_field_IO) :: tmp_IO
!
!
      tmp_IO%num_r_fld_IO = r_fld_IO%num_r_fld_IO
      call alloc_radial_fld_name_IO(tmp_IO)
!
      call copy_radial_phys_name_IO(r_fld_IO%num_r_fld_IO,              &
     &                              r_fld_IO, tmp_IO)
      call dealloc_radial_fld_name_IO(r_fld_IO)
!
      r_fld_IO%num_r_fld_IO = r_fld_IO%num_r_fld_IO + 1
      call alloc_radial_fld_name_IO(r_fld_IO)
      call copy_radial_phys_name_IO(tmp_IO%num_r_fld_IO,                &
     &                              tmp_IO, r_fld_IO)
!
      r_fld_IO%radial_fld_name(r_fld_IO%num_r_fld_IO) = field_name
      r_fld_IO%l_radial_field(r_fld_IO%num_r_fld_IO) =  l_field
      r_fld_IO%m_radial_field(r_fld_IO%num_r_fld_IO) =  m_field
      r_fld_IO%num_r_comp_IO(r_fld_IO%num_r_fld_IO) =   num_component
      r_fld_IO%istack_r_comp_IO(r_fld_IO%num_r_fld_IO)                  &
     &   = r_fld_IO%istack_r_comp_IO(r_fld_IO%num_r_fld_IO-1)           &
     &    + r_fld_IO%num_r_comp_IO(r_fld_IO%num_r_fld_IO)
      r_fld_IO%ntot_r_comp_IO                                           &
     &   = r_fld_IO%istack_r_comp_IO(r_fld_IO%num_r_fld_IO)
!
      call dealloc_radial_fld_name_IO(tmp_IO)
!
      end subroutine append_radial_fld_name_IO
!
! -------------------------------------------------------------------
!
      subroutine alloc_radial_fld_data_IO(r_fld_IO)
!
      type(radial_field_IO), intent(inout) :: r_fld_IO
!
!
      allocate(r_fld_IO%radial_fld_IO(r_fld_IO%nri_IO,                  &
     &                                r_fld_IO%ntot_r_comp_IO))
      if(r_fld_IO%nri_IO .gt. 0) r_fld_IO%radial_fld_IO = 0.0d0
!
      end subroutine alloc_radial_fld_data_IO
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      subroutine dealloc_radial_field_IO(r_fld_IO)
!
      type(radial_field_IO), intent(inout) :: r_fld_IO
!
!
      call dealloc_radial_fld_data_IO(r_fld_IO)
      call dealloc_radial_fld_name_IO(r_fld_IO)
!
      end subroutine dealloc_radial_field_IO
!
! -------------------------------------------------------------------
!
      subroutine dealloc_radial_fld_name_IO(r_fld_IO)
!
      type(radial_field_IO), intent(inout) :: r_fld_IO
!
!
      if(allocated(r_fld_IO%num_r_comp_IO)) then 
        deallocate( r_fld_IO%num_r_comp_IO )
        deallocate( r_fld_IO%istack_r_comp_IO )
        deallocate( r_fld_IO%radial_fld_name )
      end if
!
      end subroutine dealloc_radial_fld_name_IO
!
! -------------------------------------------------------------------
!
      subroutine dealloc_radial_fld_data_IO(r_fld_IO)
!
      type(radial_field_IO), intent(inout) :: r_fld_IO
!
!
      if(allocated(r_fld_IO%radial_fld_IO))                             &
     &       deallocate(r_fld_IO%radial_fld_IO)
!
      end subroutine dealloc_radial_fld_data_IO
!
! -------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine cal_istack_radial_fld_comp_IO(r_fld_IO)
!
      type(radial_field_IO), intent(inout) :: r_fld_IO
!
      integer(kind = kint) :: inum
!
!
      r_fld_IO%istack_r_comp_IO(0) = 0
      do inum = 1, r_fld_IO%num_r_fld_IO
        r_fld_IO%istack_r_comp_IO(inum)                                 &
     &       = r_fld_IO%istack_r_comp_IO(inum-1)                        &
     &        + r_fld_IO%num_r_comp_IO(inum)
      end do
      r_fld_IO%ntot_r_comp_IO                                           &
     &      = r_fld_IO%istack_r_comp_IO(r_fld_IO%num_r_fld_IO)
!
      end subroutine cal_istack_radial_fld_comp_IO
!
! -------------------------------------------------------------------
!
      subroutine copy_radial_phys_name_IO(num, org_fld_IO, new_fld_IO)
!
      integer(kind = kint), intent(in) :: num
      type(radial_field_IO), intent(in) :: org_fld_IO
      type(radial_field_IO), intent(inout) :: new_fld_IO
!
!
      new_fld_IO%istack_r_comp_IO(0) = org_fld_IO%istack_r_comp_IO(0)
      if(num .le. 0) return
!
!$omp parallel workshare
      new_fld_IO%radial_fld_name(1:num)                                 &
     &     = org_fld_IO%radial_fld_name(1:num)
      new_fld_IO%num_r_comp_IO(1:num) = org_fld_IO%num_r_comp_IO(1:num)
      new_fld_IO%istack_r_comp_IO(1:num)                                &
     &     = org_fld_IO%istack_r_comp_IO(1:num)
!$omp end parallel workshare
!
      end subroutine copy_radial_phys_name_IO
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      subroutine check_radial_fld_name_4_IO(id_field, r_fld_IO)
!
      integer(kind = kint), intent(in) :: id_field
      type(radial_field_IO), intent(in) :: r_fld_IO
!
      integer(kind = kint) :: k
!
!
      write(id_field,*) 'r_fld_IO%num_r_fld_IO', r_fld_IO%num_r_fld_IO
      write(id_field,*) 'r_fld_IO%num_r_comp_IO',                       &
     &                 r_fld_IO%num_r_comp_IO
      write(id_field,*) 'r_fld_IO%radial_fld_name'
      do k = 1, r_fld_IO%num_r_fld_IO
        write(id_field,*) k, trim(r_fld_IO%radial_fld_name(k)), '  ',   &
     &      r_fld_IO%l_radial_field(k), r_fld_IO%m_radial_field(k)
      end do
!
      end subroutine check_radial_fld_name_4_IO
!
! -----------------------------------------------------------------------
!
      end module t_radial_field_data_IO
