!>@file   ctl_block_platforms_IO.f90
!!        module ctl_block_platforms_IO
!!
!!@author H. Matsui
!!@date Programmed in Sep., 2006
!!@n    Modified in Nov., 2006
!!
!> @brief Control input routine for time step parameters
!!
!!@verbatim
!!      subroutine read_control_platforms(hd_block, plt, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(platform_data_control), intent(inout), target ::   plt
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_control_platforms(plt, c_buf)
!!        type(platform_data_control), intent(in) :: plt
!!        type(buffer_for_control), intent(inout)  :: c_buf
!! ------------------------------------------------------------------
!!      Example of control parameters
!!
!!    begin data_files_def
!!      debug_flag_ctl            'ON'
!!
!!      num_subdomain_ctl           2
!!      num_smp_ctl                 4
!!
!!      mesh_file_prefix            'mesh/in'
!!
!!      sph_file_prefix             'sph_shell/in'
!!
!!      coriolis_int_file_name      'sph_shell/rot_int.dat'
!!      boundary_data_file_name     'bc_spec.dat'
!!      radial_field_file_name      'radial_data.dat'
!!
!!      interpolate_sph_to_fem_ctl  'sph_shell/sph_to_fem'
!!      interpolate_fem_to_sph_ctl  'sph_shell/fem_to_sph'
!!
!!      field_file_prefix           'field/out'
!!      restart_file_prefix         'restart/rst'
!!
!!      spectr_field_file_prefix    'sph_spectr/spectr'
!!
!!      rayleigh_spectr_dir            'Checkpoints/'
!!      rayleigh_field_dir             'Spherical_3D/'
!!
!!      mesh_file_fmt_ctl           'ascii'
!!      restart_file_fmt_ctl        'ascii'
!!      field_file_fmt_ctl          'ucd_ascii'
!!      sph_file_fmt_ctl            'ascii'
!!      spectr_field_fmt_ctl        'ascii'
!!      itp_file_fmt_ctl            'ascii'
!!      coriolis_file_fmt_ctl       'ascii'
!!
!!      delete_original_data_flag       'YES'
!!    end data_files_def
!! ------------------------------------------------------------------
!!@endverbatim
!>@n
!
      module ctl_block_platforms_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_platforms
!
      implicit  none
!
      private :: read_platform_ctl_items_c
      private :: set_platform_ctl_flag_c
      private :: exit_platform_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_control_platforms(hd_block, plt, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(platform_data_control), intent(inout), target ::   plt
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(plt), c_buf,         &
     &                             read_platform_ctl_items_c,           &
     &                             set_platform_ctl_flag_c,             &
     &                             exit_platform_ctl_flag_c)
!
      end subroutine read_control_platforms
!
!  ---------------------------------------------------------------------
!
      subroutine write_control_platforms(plt, c_buf)
!
      use write_control_elements
      use ctl_data_platforms_IO
!
      type(platform_data_control), intent(in) :: plt
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(plt%flag_platform_ctl .eqv. .FALSE.) return
!
      maxlen = max_label_len_paltform_ctl(izero)
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       plt%block_name)
      call write_platform_ctl_items(maxlen, plt, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      plt%block_name)
!
      end subroutine write_control_platforms
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_platform_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(platform_data_control), pointer :: plt
!
      call c_f_pointer(blk_ptr, plt)
      plt%flag_platform_ctl = flag
!
      end subroutine set_platform_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_platform_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(platform_data_control), pointer :: plt
!
      call c_f_pointer(blk_ptr, plt)
      exit_platform_ctl_flag_c = plt%flag_platform_ctl
!
      end function exit_platform_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_platform_ctl_items_c(blk_ptr, c_buf)
!
      use ctl_data_platforms_IO
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(platform_data_control), pointer :: plt
!
      call c_f_pointer(blk_ptr, plt)
      call read_platform_ctl_items(plt, c_buf)
!
      end subroutine read_platform_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_platforms_IO
