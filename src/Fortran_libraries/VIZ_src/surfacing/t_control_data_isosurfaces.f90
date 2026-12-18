!>@file   t_control_data_isosurfaces.f90
!!@brief  module t_control_data_isosurfaces
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for isosurfaces
!!
!!@verbatim
!!      subroutine alloc_iso_ctl_stract(num, iso_ctls)
!!      subroutine dealloc_iso_ctl_stract(iso_ctls)
!!      subroutine init_iso_ctls_labels(hd_block, iso_ctls)
!!        integer(kind = kint), intent(in) :: num
!!        character(len=kchara), intent(in) :: hd_block
!!        type(isosurf_controls), intent(inout) :: iso_ctls
!!      subroutine dup_iso_ctls_list(ist_org, ist_new, nitem,           &
!!     &                             org_iso_ctls, new_iso_ctls)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(isosurf_controls), intent(in) ::    org_iso_ctls
!!        type(isosurf_controls), intent(inout) :: new_iso_ctls
!!
!!       subroutine add_fields_4_isos_to_fld_ctl(iso_ctls, field_ctl)
!!        type(isosurf_controls), intent(in) :: iso_ctls
!!        type(ctl_array_c3), intent(inout) :: field_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array isosurface_ctl
!!      file   isosurface_ctl   'ctl_iso_p_n1e4'
!!      file   isosurface_ctl   'ctl_iso_p_p1e4'
!!    end array isosurface_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_isosurfaces
!
      use m_precision
!
      use m_machine_parameter
      use t_control_data_4_iso
!
      implicit  none
!
!
      type isosurf_controls
!>        Control block name
        character(len = kchara) :: block_name = 'isosurface_ctl'
!>        # of Structure for isosurface control
        integer(kind = kint) :: num_iso_ctl = 0
!>        file name for isosurface control
        character(len = kchara), allocatable :: fname_iso_ctl(:)
!>        Structure for isosurface control
        type(iso_ctl), allocatable :: iso_ctl_struct(:)
      end type isosurf_controls
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_iso_ctl_stract(num, iso_ctls)
!
      integer(kind = kint), intent(in) :: num
      type(isosurf_controls), intent(inout) :: iso_ctls
!
      iso_ctls%num_iso_ctl = num
      allocate(iso_ctls%iso_ctl_struct(iso_ctls%num_iso_ctl))
      allocate(iso_ctls%fname_iso_ctl(iso_ctls%num_iso_ctl))
!
      end subroutine alloc_iso_ctl_stract
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_iso_ctl_stract(iso_ctls)
!
      type(isosurf_controls), intent(inout) :: iso_ctls
!
      integer(kind = kint) :: i
!
      if(allocated(iso_ctls%iso_ctl_struct) .eqv. .FALSE.) return
!
      do i = 1, iso_ctls%num_iso_ctl
        call dealloc_cont_dat_4_iso(iso_ctls%iso_ctl_struct(i))
      end do
      deallocate(iso_ctls%iso_ctl_struct, iso_ctls%fname_iso_ctl)
      iso_ctls%num_iso_ctl = 0
!
      end subroutine dealloc_iso_ctl_stract
!
!  ---------------------------------------------------------------------
!
      subroutine init_iso_ctls_labels(hd_block, iso_ctls)
!
      character(len=kchara), intent(in) :: hd_block
      type(isosurf_controls), intent(inout) :: iso_ctls
!
      iso_ctls%num_iso_ctl = 0
      iso_ctls%block_name = hd_block
!
      end subroutine init_iso_ctls_labels
!
!  ---------------------------------------------------------------------
!
      subroutine dup_iso_ctls_list(ist_org, ist_new, nitem,             &
     &                             org_iso_ctls, new_iso_ctls)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(isosurf_controls), intent(in) ::    org_iso_ctls
      type(isosurf_controls), intent(inout) :: new_iso_ctls
!
      integer(kind = kint) :: i
!
      do i = 1, nitem
        call dup_control_4_iso(org_iso_ctls%iso_ctl_struct(ist_org+i),  &
                               new_iso_ctls%iso_ctl_struct(ist_new+i))
        new_iso_ctls%fname_iso_ctl(ist_new+i)                           &
     &                        = org_iso_ctls%fname_iso_ctl(ist_org+i)
      end do
!
      end subroutine dup_iso_ctls_list
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine add_fields_4_isos_to_fld_ctl(iso_ctls, field_ctl)
!
      use t_control_array_character3
!
      type(isosurf_controls), intent(in) :: iso_ctls
      type(ctl_array_c3), intent(inout) :: field_ctl
      integer(kind = kint) :: i_iso
!
!
      do i_iso = 1, iso_ctls%num_iso_ctl
        call add_fields_4_iso_to_fld_ctl                                &
     &     (iso_ctls%iso_ctl_struct(i_iso), field_ctl)
      end do
!
      end subroutine add_fields_4_isos_to_fld_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_isosurfaces
