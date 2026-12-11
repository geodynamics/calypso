!>@file   ctl_data_fld_on_psf_IO_wrap.f90
!!        module ctl_data_fld_on_psf_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control data IO for field list for visualizer
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_fld_on_psf(id_control, hd_block,  &
!!     &                                        file_name, fld_on_psf_c,&
!!     &                                        c_buf, error_file)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(field_on_psf_ctl), intent(inout), target :: fld_on_psf_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!      subroutine read_ctl_file_fld_on_psf(id_control, file_name,      &
!!     &                                    hd_block, fld_on_psf_c)
!!      subroutine read_ctl_block_fld_on_psf(id_control, hd_block,      &
!!     &                                     fld_on_psf_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(field_on_psf_ctl), intent(inout) :: fld_on_psf_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_block_fld_on_psf(id_control, hd_block, &
!!     &                                       file_name, fld_on_psf_c, &
!!     &                                       c_buf)
!!      subroutine write_ctl_file_fld_on_psf(id_control, file_name,     &
!!     &                                     fld_on_psf_c)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(field_on_psf_ctl), intent(inout), target :: fld_on_psf_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!      List of flags  (Not used currently)
!!    noise_type:             'external_file' or 'random'
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  begin cube_noise_ctl
!!    noise_type             'external_file'
!!    noise_file_prefix      'noise/noise_64'
!!    noise_file_format      'gzip'
!!
!!    noise_resolution          256
!!    noise_step_size            20
!!
!!    noise_cube_size          0.4
!!    noise_delta_x            0.01
!!  end cube_noise_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_fld_on_psf_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use t_control_data_4_fld_on_psf
!
      implicit  none
!
      private :: set_field_on_psf_ctl_flag_c
      private :: exit_field_on_psf_ctl_flag_c
      private :: read_field_on_psf_ctl_items_c
      private :: write_field_on_psf_ctl_items_c
      private :: init_field_on_psf_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_fld_on_psf(id_control, hd_block,    &
     &                                        file_name, fld_on_psf_c,  &
     &                                        c_buf, error_file)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(field_on_psf_ctl), intent(inout), target :: fld_on_psf_c
      type(buffer_for_control), intent(inout)  :: c_buf
      logical, intent(inout) :: error_file
!
!
      call select_read_control_block(id_control, hd_block, file_name,   &
     &                          c_loc(fld_on_psf_c), c_buf, error_file, &
     &                          read_field_on_psf_ctl_items_c,          &
     &                          init_field_on_psf_ctl_label_c,          &
     &                          set_field_on_psf_ctl_flag_c,            &
     &                          exit_field_on_psf_ctl_flag_c)
!
      end subroutine sel_read_ctl_block_fld_on_psf
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_fld_on_psf(id_control, file_name,        &
     &                                    hd_block, fld_on_psf_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(field_on_psf_ctl), intent(inout), target :: fld_on_psf_c
!
!
      call read_control_file(id_control, file_name,                     &
     &                       hd_block, c_loc(fld_on_psf_c),             &
     &                       read_field_on_psf_ctl_items_c,             &
     &                       init_field_on_psf_ctl_label_c,             &
     &                       set_field_on_psf_ctl_flag_c,               &
     &                       exit_field_on_psf_ctl_flag_c)
!
      end subroutine read_ctl_file_fld_on_psf
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_fld_on_psf(id_control, hd_block,        &
     &                                     fld_on_psf_c, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(field_on_psf_ctl), intent(inout), target :: fld_on_psf_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(id_control, hd_block,                &
     &                             c_loc(fld_on_psf_c), c_buf,          &
     &                             read_field_on_psf_ctl_items_c,       &
     &                             set_field_on_psf_ctl_flag_c,         &
     &                             exit_field_on_psf_ctl_flag_c)
!
      end subroutine read_ctl_block_fld_on_psf
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_fld_on_psf(id_control, hd_block,   &
     &                                        file_name, fld_on_psf_c,  &
     &                                        c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(field_on_psf_ctl), intent(in), target :: fld_on_psf_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(id_control, hd_block, file_name,   &
    &                                c_loc(fld_on_psf_c), c_buf,        &
    &                                write_field_on_psf_ctl_items_c)
!
      end subroutine sel_write_ctl_block_fld_on_psf
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_fld_on_psf(id_control, file_name,       &
     &                                     fld_on_psf_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      type(field_on_psf_ctl), intent(in), target :: fld_on_psf_c
!
!
      call write_control_file(id_control, file_name,                    &
     &    c_loc(fld_on_psf_c), write_field_on_psf_ctl_items_c)
!
      end subroutine write_ctl_file_fld_on_psf
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_field_on_psf_ctl_flag_c(flag, c_spctl)
!
      logical, intent(in) :: flag
      type(c_ptr) :: c_spctl
!
      type(field_on_psf_ctl), pointer :: fld_on_psf_c
!
      call c_f_pointer(c_spctl, fld_on_psf_c)
      fld_on_psf_c%flag_field_on_psf = flag
!
      end subroutine set_field_on_psf_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_field_on_psf_ctl_flag_c(c_spctl)
!
      type(c_ptr) :: c_spctl
      type(field_on_psf_ctl), pointer :: fld_on_psf_c
!
      call c_f_pointer(c_spctl, fld_on_psf_c)
      exit_field_on_psf_ctl_flag_c = fld_on_psf_c%flag_field_on_psf
!
      end function exit_field_on_psf_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_field_on_psf_ctl_items_c(id_control,              &
     &                                         c_spctl, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: c_spctl
!
      type(field_on_psf_ctl), pointer :: fld_on_psf_c
!
      call c_f_pointer(c_spctl, fld_on_psf_c)
      call read_fld_on_psf_ctl_items(id_control, fld_on_psf_c, c_buf)
!
      end subroutine read_field_on_psf_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_field_on_psf_ctl_items_c(id_control,             &
     &                                          c_spctl, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: c_spctl
!
      type(field_on_psf_ctl), pointer :: fld_on_psf_c
!
      call c_f_pointer(c_spctl, fld_on_psf_c)
      call write_fld_on_psf_control(id_control, fld_on_psf_c,           &
     &                              c_buf%level)
!
      end subroutine write_field_on_psf_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_field_on_psf_ctl_label_c(hd_block, c_spctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: c_spctl
!
      type(field_on_psf_ctl), pointer :: fld_on_psf_c
!
      call c_f_pointer(c_spctl, fld_on_psf_c)
      call init_fld_on_psf_control(hd_block, fld_on_psf_c)
!
      end subroutine init_field_on_psf_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_fld_on_psf_IO_wrap
