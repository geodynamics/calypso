!>@file   ctl_array_isosurfs_IO_wrap.f90
!!@brief  module ctl_array_isosurfs_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for isosurfaces
!!
!!@verbatim
!!      subroutine sel_read_isosurfs_ctl_array(id_control, hd_block,    &
!!     &                                       iso_ctls, c_buf)
!!      subroutine sel_write_isosurfs_ctl_array(id_control, hd_block,   &
!!     &                                        iso_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(isosurf_controls), intent(inout), target :: iso_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_isosurf_control(idx_in, hd_block, iso_ctls)
!!      subroutine delete_isosurf_control(idx_in, iso_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(isosurf_controls), intent(inout), target :: iso_ctls
!!@endverbatim
      module ctl_array_isosurfs_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_isosurfaces
!
      implicit  none
!
      private :: sel_read_each_isosurf_ctl_c
      private :: sel_write_each_isosurf_ctl_c
      private :: append_isosurf_control_c
      private :: num_iso_ctl_c
      private :: check_iso_ctl_stract_c
      private :: alloc_iso_ctl_stract_c
      private :: dealloc_iso_ctl_stract_c
      private :: init_one_iso_ctl_c
      private :: dup_ctls_4_iso_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_isosurfs_ctl_array(id_control, hd_block,      &
     &                                       iso_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(isosurf_controls), intent(inout), target :: iso_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(id_control, hd_block,           &
     &                                   c_loc(iso_ctls), c_buf,        &
     &                                   check_iso_ctl_stract_c,        &
     &                                   num_iso_ctl_c,                 &
     &                                   alloc_iso_ctl_stract_c,        &
     &                                   append_isosurf_control_c,      &
     &                                   sel_read_each_isosurf_ctl_c)
!
      end subroutine sel_read_isosurfs_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_isosurfs_ctl_array(id_control, hd_block,     &
     &                                        iso_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(isosurf_controls), intent(in), target :: iso_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(id_control, hd_block,          &
     &                                   c_loc(iso_ctls), c_buf,        &
     &                                   check_iso_ctl_stract_c,        &
     &                                   num_iso_ctl_c,                 &
     &                                   sel_write_each_isosurf_ctl_c)
!
      end subroutine sel_write_isosurfs_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_isosurf_control(idx_in, hd_block, iso_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(isosurf_controls), intent(inout), target :: iso_ctls
!
!
      call append_isosurf_control_c(idx_in, hd_block, c_loc(iso_ctls))
!
      end subroutine append_isosurf_control
!
! -----------------------------------------------------------------------
!
      subroutine delete_isosurf_control(idx_in, iso_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(isosurf_controls), intent(inout), target :: iso_ctls
!
      type(isosurf_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(iso_ctls),        &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_iso_ctl_c,                  &
     &                                  alloc_iso_ctl_stract_c,         &
     &                                  dealloc_iso_ctl_stract_c,       &
     &                                  dup_ctls_4_iso_c)
!
      end subroutine delete_isosurf_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_isosurf_ctl_c(idx, id_ctl, hd_block,     &
     &                                       blk_ptr, c_buf)
!
      use ctl_data_isosurface_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(isosurf_controls), pointer :: iso_ctls
!
      call c_f_pointer(blk_ptr, iso_ctls)
      call sel_read_ctl_file_isosurface(idx, id_ctl, hd_block,          &
     &                                  iso_ctls%fname_iso_ctl(idx),    &
     &                                  iso_ctls%iso_ctl_struct(idx),   &
     &                                  c_buf)
!
      end subroutine sel_read_each_isosurf_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_each_isosurf_ctl_c(idx, id_ctl, hd_block,    &
     &                                        blk_ptr, c_buf)
!
      use ctl_data_isosurface_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(isosurf_controls), pointer :: iso_ctls
!
      call c_f_pointer(blk_ptr, iso_ctls)
      call sel_write_ctl_file_isosurface(idx, id_ctl, hd_block,         &
     &                                   iso_ctls%fname_iso_ctl(idx),   &
     &                                   iso_ctls%iso_ctl_struct(idx),  &
     &                                   c_buf)
!
      end subroutine sel_write_each_isosurf_ctl_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_isosurf_control_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(isosurf_controls), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_iso_ctl_c,                  &
     &                                  alloc_iso_ctl_stract_c,         &
     &                                  dealloc_iso_ctl_stract_c,       &
     &                                  init_one_iso_ctl_c,             &
     &                                  dup_ctls_4_iso_c)
!
      end subroutine append_isosurf_control_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_iso_ctl_c(blk_ptr)
!
      integer(kind = kint) :: num_iso_ctl_c
      type(c_ptr) :: blk_ptr
      type(isosurf_controls), pointer :: iso_ctls
!
      call c_f_pointer(blk_ptr, iso_ctls)
      num_iso_ctl_c = iso_ctls%num_iso_ctl
!
      end function num_iso_ctl_c
!
!  ---------------------------------------------------------------------
!
      logical function check_iso_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(isosurf_controls), pointer :: iso_ctls
!
      call c_f_pointer(blk_ptr, iso_ctls)
      check_iso_ctl_stract_c = allocated(iso_ctls%iso_ctl_struct)
!
      end function check_iso_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_iso_ctl_stract_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(isosurf_controls), pointer :: iso_ctls
!
      call c_f_pointer(blk_ptr, iso_ctls)
      call alloc_iso_ctl_stract(nitem, iso_ctls)
!
      end subroutine alloc_iso_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_iso_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(isosurf_controls), pointer :: iso_ctls
!
      call c_f_pointer(blk_ptr, iso_ctls)
      call dealloc_iso_ctl_stract(iso_ctls)
!
      end subroutine dealloc_iso_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_iso_ctl_c(idx, hd_block, blk_ptr)
!
      use ctl_data_isosurface_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(isosurf_controls), pointer :: iso_ctls
!
      call c_f_pointer(blk_ptr, iso_ctls)
      call init_iso_ctl_stract(hd_block,                                &
     &                         iso_ctls%iso_ctl_struct(idx))
      iso_ctls%fname_iso_ctl(idx) = 'NO_FILE'
!
      end subroutine init_one_iso_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_ctls_4_iso_c(ist_org, ist_new, nitem,              &
     &                            org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(isosurf_controls), pointer :: org_iso_ctls
      type(isosurf_controls), pointer :: new_iso_ctls
!
      call c_f_pointer(org_ptr, org_iso_ctls)
      call c_f_pointer(new_ptr, new_iso_ctls)
      call dup_iso_ctls_list(ist_org, ist_new, nitem,                   &
     &                       org_iso_ctls, new_iso_ctls)
!
      end subroutine dup_ctls_4_iso_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_isosurfs_IO_wrap
