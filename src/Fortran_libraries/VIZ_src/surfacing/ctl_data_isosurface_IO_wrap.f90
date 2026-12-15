!>@file   ctl_data_isosurface_IO_wrap.f90
!!        module ctl_data_isosurface_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_file_isosurface(icount, id_ctl,         &
!!     &                                        hd_block, file_name,    &
!!     &                                        iso_c, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(iso_ctl), intent(inout), target :: iso_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_file_isosurface(icount, id_ctl,        &
!!     &                                         hd_block, file_name,   &
!!     &                                         iso_c, c_buf)
!!      subroutine write_ctl_file_isosurface(id_ctl, file_name, iso_c)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(iso_ctl), intent(inout), target :: iso_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!     example of control for Kemo's surface rendering
!!
!!  begin isosurface_ctl
!!    isosurface_file_prefix    'psf'
!!    isosurface_file_format     ucd
!!
!!    begin isosurf_define
!!      isosurf_field        pressure
!!      isosurf_component      scalar
!!      isosurf_value            4000.0
!!
!!      array isosurf_area_ctl
!!        isosurf_area_ctl   inner_core   end
!!        isosurf_area_ctl   outer_core   end
!!      end array isosurf_area_ctl
!!    end isosurf_define
!!
!!    begin field_on_isosurf
!!      result_type      constant
!!      result_value     0.7
!!      array output_field
!!        output_field    velocity         vector   end
!!        output_field    magnetic_field   radial   end
!!      end array output_field
!!    end field_on_isosurf
!!  end isosurface_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_isosurface_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_4_iso
!
      implicit  none
!
      private :: read_ctl_file_isosurface_c
      private :: read_ctl_data_isosurface_w_def
      private :: read_ctl_data_isosurface_c
!
      private :: set_isosurface_ctl_flag_c
      private :: exit_isosurface_ctl_flag_c
      private :: read_isosurface_ctl_c
      private :: write_isosurface_ctl_c
      private :: init_isosurface_ctl_label_c
!
      character(len=kchara), parameter, private                         &
     &             :: hd_isosurf_ctl = 'isosurface_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_iso_ctl = 'isosurf_rendering'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_isosurface(icount, id_ctl,           &
     &                                        hd_block, file_name,      &
     &                                        iso_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(iso_ctl), intent(inout), target :: iso_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, id_ctl, hd_block,          &
     &                               file_name, c_loc(iso_c), c_buf,    &
     &                               read_ctl_file_isosurface_c,        &
     &                               read_ctl_data_isosurface_c)
!
      end subroutine sel_read_ctl_file_isosurface
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_file_isosurface(icount, id_ctl,          &
     &                                         hd_block, file_name,     &
     &                                         iso_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(iso_ctl), intent(in), target :: iso_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, id_ctl, hd_block,          &
    &                                file_name, c_loc(iso_c), c_buf,    &
    &                                write_isosurface_ctl_c,            &
    &                                exit_isosurface_ctl_flag_c)
!
      end subroutine sel_write_ctl_file_isosurface
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_isosurface(id_ctl, file_name, iso_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      type(iso_ctl), intent(in), target :: iso_c
!
!
      call write_control_file(id_ctl, file_name, c_loc(iso_c),          &
     &                        write_isosurface_ctl_c)
!
      end subroutine write_ctl_file_isosurface
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_isosurface_c(id_ctl, file_name,          &
     &                                      hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_file(id_ctl, file_name,                         &
     &                       hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_isosurface_w_def,            &
     &                       init_isosurface_ctl_label_c,               &
     &                       exit_isosurface_ctl_flag_c)
!
      end subroutine read_ctl_file_isosurface_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_isosurface_w_def(id_ctl, hd_block,       &
     &                                          blk_ptr, c_buf)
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
      call read_ctl_data_isosurface_c(id_ctl, hd_block, blk_ptr, c_buf)
      if(c_buf%error_file) return
!
      call read_control_block_loop(id_ctl, hd_isosurf_ctl,              &
     &                             blk_ptr, c_buf,                      &
     &                             read_isosurface_ctl_c,               &
     &                             set_isosurface_ctl_flag_c,           &
     &                             exit_isosurface_ctl_flag_c)
      if(c_buf%error_file) return
!
      call read_control_block_loop(id_ctl, hd_iso_ctl, blk_ptr, c_buf,  &
     &                             read_isosurface_ctl_c,               &
     &                             set_isosurface_ctl_flag_c,           &
     &                             exit_isosurface_ctl_flag_c)
      if(c_buf%error_file) return
!
      end subroutine read_ctl_data_isosurface_w_def
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_isosurface_c(id_ctl, hd_block,           &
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
      call read_control_block_loop(id_ctl, hd_block,                    &
     &                             blk_ptr, c_buf,                      &
     &                             read_isosurface_ctl_c,               &
     &                             set_isosurface_ctl_flag_c,           &
     &                             exit_isosurface_ctl_flag_c)
!
      end subroutine read_ctl_data_isosurface_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_isosurface_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(iso_ctl), pointer :: iso_c
!
      call c_f_pointer(blk_ptr, iso_c)
      iso_c%flag_iso_ctl = flag
!
      end subroutine set_isosurface_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_isosurface_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(iso_ctl), pointer :: iso_c
!
      call c_f_pointer(blk_ptr, iso_c)
      exit_isosurface_ctl_flag_c = iso_c%flag_iso_ctl
!
      end function exit_isosurface_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_isosurface_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_isosurface_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(iso_ctl), pointer :: iso_c
!
      call c_f_pointer(blk_ptr, iso_c)
      call read_iso_control_items(id_ctl, iso_c, c_buf)
!
      end subroutine read_isosurface_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_isosurface_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_isosurface_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(iso_ctl), pointer :: iso_c
!
      call c_f_pointer(blk_ptr, iso_c)
      call write_iso_control_data(id_ctl, iso_c, c_buf)
!
      end subroutine write_isosurface_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_isosurface_ctl_label_c(hd_block, blk_ptr)
!
      use ctl_data_isosurface_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(iso_ctl), pointer :: iso_c
!
      call c_f_pointer(blk_ptr, iso_c)
      call init_iso_ctl_stract(hd_block, iso_c)
!
      end subroutine init_isosurface_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_isosurface_IO_wrap
