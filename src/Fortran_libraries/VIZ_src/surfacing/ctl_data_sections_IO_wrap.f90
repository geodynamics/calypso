!>@file   ctl_data_sections_IO_wrap.f90
!!        module ctl_data_sections_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in Dec. 2026
!!
!>@brief  control block IO for cross sectioning
!!
!!@verbatim
!!      subroutine sel_reads_ctl_sectioninig(icount, id_ctl, hd_block,  &
!!     &                                     file_name, psf_c, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(psf_ctl), intent(inout), target :: psf_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_sectioning(icount, id_ctl, hd_block,   &
!!     &                                    file_name, psf_c, c_buf)
!!      subroutine write_ctl_file_sectioning(id_ctl, file_name, psf_c)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(psf_ctl), intent(inout), target :: psf_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!!! example of control for Kemo's surface rendering
!!
!!  begin cross_section_ctl
!!    section_file_prefix    'psf'
!!    section_file_format     ucd
!!
!!    begin surface_define
!!      section_method    equation
!!  
!!      array coefs_ctl
!!        coefs_ctl  x2     1.0
!!        coefs_ctl  y2     1.0
!!        coefs_ctl  z2     0.0
!!        coefs_ctl  xy     0.0
!!        coefs_ctl  yz     0.0
!!        coefs_ctl  zx     0.0
!!        coefs_ctl  x      0.0
!!        coefs_ctl  y      0.0
!!        coefs_ctl  z      0.0
!!        coefs_ctl  const  1.0
!!      end array coefs_ctl
!!  
!!      array section_area_ctl
!!        section_area_ctl   outer_core
!!      end array section_area_ctl
!!    end surface_define
!!  
!!    begin output_field_define
!!      array  output_field
!!        output_field    velocity         vector
!!        output_field    magnetic_field   radial
!!      end  array output_field
!!    end output_field_define
!!  end  cross_section_ctl
!! =======================================================
!!@endverbatim
!
      module ctl_data_sections_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_4_psf
!
      implicit  none
!
      private :: read_ctl_file_sectioning_c
      private :: read_ctl_data_section_w_def
      private :: read_ctl_data_sectioning_c
!
      private :: set_section_ctl_flag_c
      private :: exit_section_ctl_flag_c
      private :: read_section_control_c
      private :: write_section_control_c
      private :: init_section_ctl_label_c
!
      character(len=kchara), parameter, private                         &
     &             :: hd_section_ctl = 'cross_section_ctl'
!      Deprecated labels
      character(len=kchara), parameter, private                         &
     &             :: hd_psf_ctl = 'surface_rendering'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_reads_ctl_sectioninig(icount, id_ctl, hd_block,    &
     &                                     file_name, psf_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(psf_ctl), intent(inout), target :: psf_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, id_ctl, hd_block,          &
     &                               file_name, c_loc(psf_c), c_buf,    &
     &                               read_ctl_file_sectioning_c,        &
     &                               read_ctl_data_sectioning_c)
!
      end subroutine sel_reads_ctl_sectioninig
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_sectioning(icount, id_ctl, hd_block,     &
     &                                    file_name, psf_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(psf_ctl), intent(in), target :: psf_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_write_control_block(icount, id_ctl, hd_block,         &
     &                                file_name, c_loc(psf_c), c_buf,   &
     &                                write_section_control_c,          &
     &                                exit_section_ctl_flag_c)
!
      end subroutine sel_write_ctl_sectioning
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_sectioning_c(id_ctl, file_name,          &
     &                                      hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_file(id_ctl, file_name,                         &
     &                       hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_section_w_def,               &
     &                       init_section_ctl_label_c,                  &
     &                       exit_section_ctl_flag_c)
!
      end subroutine read_ctl_file_sectioning_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_section_w_def(id_ctl, hd_block,          &
     &                                       blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_ctl_data_sectioning_c(id_ctl, hd_block,                 &
     &                                blk_ptr, c_buf)
      if(c_buf%error_file) return
!
      call read_control_block_loop(id_ctl, hd_section_ctl,              &
     &                             blk_ptr, c_buf,                      &
     &                             read_section_control_c,              &
     &                             set_section_ctl_flag_c,              &
     &                             exit_section_ctl_flag_c)
      if(c_buf%error_file) return
!
      call read_control_block_loop(id_ctl, hd_psf_ctl, blk_ptr, c_buf,  &
     &                             read_section_control_c,              &
     &                             set_section_ctl_flag_c,              &
     &                             exit_section_ctl_flag_c)
      if(c_buf%error_file) return
!
      end subroutine read_ctl_data_section_w_def
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_sectioning_c(id_ctl, hd_block,           &
     &                                      blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_block_loop(id_ctl, hd_block, blk_ptr, c_buf,    &
     &                             read_section_control_c,              &
     &                             set_section_ctl_flag_c,              &
     &                             exit_section_ctl_flag_c)
!
      end subroutine read_ctl_data_sectioning_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_sectioning(id_ctl, file_name, psf_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      type(psf_ctl), intent(in), target :: psf_c
!
!
      call write_control_file(id_ctl, file_name, c_loc(psf_c),          &
     &                        write_section_control_c)
!
      end subroutine write_ctl_file_sectioning
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_section_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(psf_ctl), pointer :: psf_c
!
      call c_f_pointer(blk_ptr, psf_c)
      psf_c%flag_psf_ctl = flag
!
      end subroutine set_section_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_section_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(psf_ctl), pointer :: psf_c
!
      call c_f_pointer(blk_ptr, psf_c)
      exit_section_ctl_flag_c = psf_c%flag_psf_ctl
!
      end function exit_section_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_section_control_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_section_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(psf_ctl), pointer :: psf_c
!
      call c_f_pointer(blk_ptr, psf_c)
      call read_psf_control_items(id_ctl, psf_c, c_buf)
!
      end subroutine read_section_control_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_section_control_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_section_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(psf_ctl), pointer :: psf_c
!
      call c_f_pointer(blk_ptr, psf_c)
      call write_psf_control_data(id_ctl, psf_c, c_buf)
!
      end subroutine write_section_control_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_section_ctl_label_c(hd_block, blk_ptr)
!
      use ctl_data_section_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(psf_ctl), pointer :: psf_c
!
      call c_f_pointer(blk_ptr, psf_c)
      call init_psf_ctl_stract(hd_block, psf_c)
!
      end subroutine init_section_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_sections_IO_wrap
