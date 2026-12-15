!>@file   ctl_data_gen_sph_IO_wrap.f90
!!        module ctl_data_gen_sph_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control data IO for parallel spherical shell configuration
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_sph_grids(id_control, hd_block,   &
!!     &                                     file_name, psph_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(parallel_sph_shell_control),                             &
!!     &                         intent(inout), target :: psph_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_block_sph_grids(id_control, hd_block,  &
!!     &                                       file_name, psph_ctl,     &
!!     &                                       c_buf)
!!      subroutine write_ctl_file_gen_sph_grids(id_control, file_name,  &
!!     &                                        psph_ctl)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(parallel_sph_shell_control),                             &
!!     &                         intent(in), target :: psph_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!    begin FEM_mesh_ctl
!!      ...
!!    end FEM_mesh_ctl
!!
!!    begin num_domain_ctl
!!      num_radial_domain_ctl         2
!!      num_horizontal_domain_ctl     2
!!      ...
!!    end num_domain_ctl
!!
!!    begin shell_define_ctl
!!      sph_coef_type_ctl       no_pole
!!      sph_grid_type_ctl       no_pole
!!      truncation_level_ctl     4
!!      longitude_symmetry_ctl   2
!!      ngrid_meridonal_ctl     12
!!      ngrid_zonal_ctl         24
!!      ...
!!    end shell_define_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_gen_sph_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_gen_sph_shell
!
      implicit  none
!
      private :: read_ctl_file_gen_sph_grids_c
      private :: read_ctl_blk_gen_sph_grids_def
      private :: read_ctl_block_gen_sph_grids_c
!
      private :: set_gen_sph_grids_ctl_flag_c
      private :: exit_gen_sph_grids_ctl_flag_c
      private :: read_gen_sph_grids_ctl_items_c
      private :: write_gen_sph_grids_ctl_items_c
      private :: init_gen_sph_grids_ctl_label_c
!
      character(len=kchara), parameter, private                         &
     &        :: hd_sph_shell = 'spherical_shell_ctl'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_sph_grids(id_control, hd_block,     &
     &                                     file_name, psph_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(parallel_sph_shell_control),                                 &
     &                       intent(inout), target :: psph_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, id_control, hd_block,      &
     &                               file_name, c_loc(psph_ctl), c_buf, &
     &                               read_ctl_file_gen_sph_grids_c,     &
     &                               read_ctl_block_gen_sph_grids_c)
!
      end subroutine sel_read_ctl_block_sph_grids
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_sph_grids(id_control, hd_block,    &
     &                                     file_name, psph_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(parallel_sph_shell_control),                                 &
     &                         intent(in), target :: psph_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, id_control, hd_block,      &
    &                                file_name, c_loc(psph_ctl), c_buf, &
    &                                write_gen_sph_grids_ctl_items_c,   &
    &                                exit_gen_sph_grids_ctl_flag_c)
!
      end subroutine sel_write_ctl_block_sph_grids
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_gen_sph_grids(id_control, file_name,    &
     &                                        psph_ctl)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      type(parallel_sph_shell_control),                                 &
     &                         intent(in), target :: psph_ctl
!
!
      call write_control_file(id_control, file_name, c_loc(psph_ctl),   &
     &                        write_gen_sph_grids_ctl_items_c)
!
      end subroutine write_ctl_file_gen_sph_grids
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_gen_sph_grids_c(id_control, file_name,   &
     &                                      hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_file(id_control, file_name,                     &
     &                       hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_blk_gen_sph_grids_def,            &
     &                       init_gen_sph_grids_ctl_label_c,            &
     &                       exit_gen_sph_grids_ctl_flag_c)
!
      end subroutine read_ctl_file_gen_sph_grids_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_blk_gen_sph_grids_def(id_ctl, hd_block,       &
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
      call read_ctl_block_gen_sph_grids_c(id_ctl, hd_block,             &
     &                                          blk_ptr, c_buf)
      if(c_buf%error_file) return
!
      call read_control_block_loop(id_ctl, hd_sph_shell,                &
     &                             blk_ptr, c_buf,                      &
     &                             read_gen_sph_grids_ctl_items_c,      &
     &                             set_gen_sph_grids_ctl_flag_c,        &
     &                             exit_gen_sph_grids_ctl_flag_c)
!
      end subroutine read_ctl_blk_gen_sph_grids_def
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_gen_sph_grids_c(id_ctl, hd_block,       &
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
      call read_control_block_loop(id_ctl, hd_block, blk_ptr, c_buf,    &
     &                             read_gen_sph_grids_ctl_items_c,      &
     &                             set_gen_sph_grids_ctl_flag_c,        &
     &                             exit_gen_sph_grids_ctl_flag_c)
!
      end subroutine read_ctl_block_gen_sph_grids_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_gen_sph_grids_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(parallel_sph_shell_control), pointer :: psph_ctl
!
      call c_f_pointer(blk_ptr, psph_ctl)
      psph_ctl%flag_sph_shell = flag
!
      end subroutine set_gen_sph_grids_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_gen_sph_grids_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(parallel_sph_shell_control), pointer :: psph_ctl
!
      call c_f_pointer(blk_ptr, psph_ctl)
      exit_gen_sph_grids_ctl_flag_c = psph_ctl%flag_sph_shell
!
      end function exit_gen_sph_grids_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_gen_sph_grids_ctl_items_c(id_control,             &
     &                                          blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(parallel_sph_shell_control), pointer :: psph_ctl
!
      call c_f_pointer(blk_ptr, psph_ctl)
      call read_parallel_shell_ctl_items(id_control, psph_ctl, c_buf)
!
      end subroutine read_gen_sph_grids_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_gen_sph_grids_ctl_items_c(id_control,            &
     &                                           blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(parallel_sph_shell_control), pointer :: psph_ctl
!
      call c_f_pointer(blk_ptr, psph_ctl)
      call write_parallel_shell_ctl(id_control, psph_ctl, c_buf%level)
!
      end subroutine write_gen_sph_grids_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_gen_sph_grids_ctl_label_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(parallel_sph_shell_control), pointer :: psph_ctl
!
      call c_f_pointer(blk_ptr, psph_ctl)
      call init_parallel_shell_ctl_label(hd_block, psph_ctl)
!
      end subroutine init_gen_sph_grids_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_gen_sph_IO_wrap
