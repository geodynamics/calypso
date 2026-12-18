!>@file   ctl_array_sections_IO_wrap.f90
!!@brief  module ctl_array_sections_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for cross sections
!!
!!@verbatim
!!      subroutine sel_read_section_ctl_array(id_control, hd_block,     &
!!     &                                      psf_ctls, c_buf)
!!      subroutine sel_read_single_section_ctl(id_control, hd_block,    &
!!     &                                       psf_ctls, c_buf)
!!      subroutine sel_write_section_ctl_array(id_control, hd_block,    &
!!     &                                       psf_ctls, c_buf)
!!      subroutine sel_write_single_section_ctl(id_control, hd_block,   &
!!     &                                         psf_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(section_controls), intent(inout), target :: psf_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_section_control(idx_in, hd_block, psf_ctls)
!!      subroutine delete_section_control(idx_in, psf_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(section_controls), intent(inout), target :: psf_ctls
!!@endverbatim
      module ctl_array_sections_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_sections
!
      implicit  none
!
      private :: sel_read_each_section_ctl_c
      private :: sel_write_each_section_ctl_c
      private :: append_section_control_c
      private :: num_psf_ctl_c
      private :: check_psf_ctl_stract_c
      private :: alloc_psf_ctl_stract_c
      private :: dealloc_psf_ctl_stract_c
      private :: init_one_psf_ctl_c
      private :: dup_ctls_4_psf_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_section_ctl_array(id_control, hd_block,       &
     &                                      psf_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(section_controls), intent(inout), target :: psf_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(id_control, hd_block,           &
     &                                   c_loc(psf_ctls), c_buf,        &
     &                                   check_psf_ctl_stract_c,        &
     &                                   num_psf_ctl_c,                 &
     &                                   alloc_psf_ctl_stract_c,        &
     &                                   append_section_control_c,      &
     &                                   sel_read_each_section_ctl_c)
!
      end subroutine sel_read_section_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_single_section_ctl(id_control, hd_block,      &
     &                                       psf_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(section_controls), intent(inout), target :: psf_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_ctl_blk_single_array(id_control, hd_block,          &
     &                                   c_loc(psf_ctls), c_buf,        &
     &                                   check_psf_ctl_stract_c,        &
     &                                   alloc_psf_ctl_stract_c,        &
     &                                   append_section_control_c,      &
     &                                   sel_read_each_section_ctl_c)
!
      end subroutine sel_read_single_section_ctl
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_section_ctl_array(id_control, hd_block,      &
     &                                       psf_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(section_controls), intent(in), target :: psf_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(id_control, hd_block,          &
     &                                   c_loc(psf_ctls), c_buf,        &
     &                                   check_psf_ctl_stract_c,        &
     &                                   num_psf_ctl_c,                 &
     &                                   sel_write_each_section_ctl_c)
!
      end subroutine sel_write_section_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_single_section_ctl(id_control, hd_block,     &
     &                                        psf_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(section_controls), intent(in), target :: psf_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_ctl_blk_single_array(id_control, hd_block,         &
     &                                    c_loc(psf_ctls), c_buf,       &
     &                                    check_psf_ctl_stract_c,       &
     &                                    sel_write_each_section_ctl_c)
!
      end subroutine sel_write_single_section_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_section_control(idx_in, hd_block, psf_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(section_controls), intent(inout), target :: psf_ctls
!
!
      call append_section_control_c(idx_in, hd_block, c_loc(psf_ctls))
!
      end subroutine append_section_control
!
! -----------------------------------------------------------------------
!
      subroutine delete_section_control(idx_in, psf_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(section_controls), intent(inout), target :: psf_ctls
!
      type(section_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(psf_ctls),        &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_psf_ctl_c,                  &
     &                                  alloc_psf_ctl_stract_c,         &
     &                                  dealloc_psf_ctl_stract_c,       &
     &                                  dup_ctls_4_psf_c)
!
      end subroutine delete_section_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_section_ctl_c(idx, id_ctl, hd_block,     &
     &                                       blk_ptr, c_buf)
!
      use ctl_data_sections_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(section_controls), pointer :: psf_ctls
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, psf_ctls)
      call sel_read_ctl_sectioninig(idx, id_ctl, hd_block,              &
     &                              psf_ctls%fname_psf_ctl(icount),     &
     &                              psf_ctls%psf_ctl_struct(icount),    &
     &                              c_buf)
!
      end subroutine sel_read_each_section_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_each_section_ctl_c(idx, id_ctl, hd_block,    &
     &                                        blk_ptr, c_buf)
!
      use ctl_data_sections_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(section_controls), pointer :: psf_ctls
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, psf_ctls)
      call sel_write_ctl_sectioning(idx, id_ctl, hd_block,              &
     &                              psf_ctls%fname_psf_ctl(icount),     &
     &                              psf_ctls%psf_ctl_struct(icount),    &
     &                              c_buf)
!
      end subroutine sel_write_each_section_ctl_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_section_control_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(section_controls), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_psf_ctl_c,                  &
     &                                  alloc_psf_ctl_stract_c,         &
     &                                  dealloc_psf_ctl_stract_c,       &
     &                                  init_one_psf_ctl_c,             &
     &                                  dup_ctls_4_psf_c)
!
      end subroutine append_section_control_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_psf_ctl_c(blk_ptr)
!
      integer(kind = kint) :: num_psf_ctl_c
      type(c_ptr) :: blk_ptr
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      num_psf_ctl_c = psf_ctls%num_psf_ctl
!
      end function num_psf_ctl_c
!
!  ---------------------------------------------------------------------
!
      logical function check_psf_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      check_psf_ctl_stract_c = allocated(psf_ctls%psf_ctl_struct)
!
      end function check_psf_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_psf_ctl_stract_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      call alloc_psf_ctl_stract(nitem, psf_ctls)
!
      end subroutine alloc_psf_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_psf_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      call dealloc_psf_ctl_stract(psf_ctls)
!
      end subroutine dealloc_psf_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_psf_ctl_c(idx, hd_block, blk_ptr)
!
      use ctl_data_section_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      call init_psf_ctl_stract(hd_block,                                &
     &                         psf_ctls%psf_ctl_struct(idx))
      psf_ctls%fname_psf_ctl(idx) = 'NO_FILE'
!
      end subroutine init_one_psf_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_ctls_4_psf_c(ist_org, ist_new, nitem,              &
     &                            org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(section_controls), pointer :: org_psf_ctls
      type(section_controls), pointer :: new_psf_ctls
!
      call c_f_pointer(org_ptr, org_psf_ctls)
      call c_f_pointer(new_ptr, new_psf_ctls)
      call dup_psf_ctls_list(ist_org, ist_new, nitem,                   &
     &                       org_psf_ctls, new_psf_ctls)
!
      end subroutine dup_ctls_4_psf_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_sections_IO_wrap
