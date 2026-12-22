!>@file   ctl_block_time_steps_IO.f90
!!        module ctl_block_time_steps_IO
!!
!!@author H. Matsui
!!@date Programmed in Sep., 2006
!!@n    Modified in Nov., 2006
!!
!> @brief Control input routine for time step parameters
!!
!!@verbatim
!!      subroutine read_control_time_step_data(hd_block, tctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(time_data_control), intent(inout), target ::   tctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_control_time_step_data(tctl, c_buf)
!!        type(time_data_control), intent(in) :: tctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!! ------------------------------------------------------------------
!!      Example of control parameters for flexible time step
!!
!!    begin time_step_ctl
!!      elapsed_time_ctl      42500.
!!
!!      flexible_step_ctl        ON
!!      dt_ctl                   5.0e-5
!!      min_delta_t_ctl          1.0e-6
!!      max_delta_t_ctl          1.0e-5
!!      max_eps_to_shrink_ctl    1.0e-1
!!      min_eps_to_expand_ctl    1.0e-1
!!
!!      ratio_to_CFL_ctl    0.3
!!
!!      start_rst_step_ctl    10
!!      end_rst_step_ctl      20
!!
!!      delta_t_check_ctl            2.0e-5
!!      delta_t_rst_ctl              1.0e-2
!!      delta_t_sectioning_ctl       1.0e-3
!!      delta_t_isosurface_ctl       1.0e-3
!!      delta_t_map_projection_ctl   1.0e-3
!!      delta_t_pvr_ctl              1.0e-2
!!      delta_t_LIC_ctl              1.0e-1
!!      delta_t_fline_ctl            1.0e-1    
!!      delta_t_fline_ctl            1.0e-1    
!!
!!      delta_t_tracer_output        1.0e-3
!!      delta_t_monitor_ctl          1.0e-4
!!      delta_t_sgs_coefs_ctl        2.0e-5
!!      delta_t_boundary_ctl         1.0e-4
!!    end time_step_ctl
!!
!! ------------------------------------------------------------------
!!
!!      Example of control parameters for fixed time step
!!
!!    begin time_step_ctl
!!      elapsed_time_ctl      42500.
!!
!!      flexible_step_ctl     OFF
!!
!!      i_step_init_ctl       0
!!      i_step_finish_ctl     2000
!!      i_step_number_ctl     2000
!!
!       i_step_check_ctl             40
!!      i_step_rst_ctl              800
!!      i_step_sectioning_ctl       400
!!      i_step_isosurface_ctl       400
!!      i_step_map_projection_ctl   400
!!      i_step_pvr_ctl              400
!!      i_step_fline_ctl            400
!!      i_step_LIC_ctl              400
!!      i_step_snapshot_ctl         800
!!      i_step_field_ctl            800
!!      i_step_monitor_ctl           40
!!      i_step_sgs_coefs_ctl       2000
!!      i_step_boundary_ctl          40
!!
!!      dt_ctl              5.0e-5
!!      time_init_ctl       0.0e-8
!!    end time_step_ctl
!!
!! ------------------------------------------------------------------
!!@endverbatim
!>@n
!
      module ctl_block_time_steps_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_time_steps
!
      implicit  none
!
      private :: read_control_time_step_items_c
      private :: set_time_data_ctl_flag_c
      private :: exit_time_data_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_control_time_step_data(hd_block, tctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(time_data_control), intent(inout), target ::   tctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(tctl), c_buf,        &
     &                             read_control_time_step_items_c,      &
     &                             set_time_data_ctl_flag_c,            &
     &                             exit_time_data_ctl_flag_c)
!
      end subroutine read_control_time_step_data
!
!  ---------------------------------------------------------------------
!
      subroutine write_control_time_step_data(tctl, c_buf)
!
      use write_control_elements
      use ctl_data_4_time_steps_IO
!
      type(time_data_control), intent(in) :: tctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(tctl%flag_tstep_ctl .eqv. .FALSE.) return
!
      maxlen = max_label_len_time_step_ctl(izero)
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       tctl%block_name)
      call write_control_time_step_items(maxlen, tctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      tctl%block_name)
!
      end subroutine write_control_time_step_data
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_time_data_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(time_data_control), pointer :: tctl
!
      call c_f_pointer(blk_ptr, tctl)
      tctl%flag_tstep_ctl = flag
!
      end subroutine set_time_data_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_time_data_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(time_data_control), pointer :: tctl
!
      call c_f_pointer(blk_ptr, tctl)
      exit_time_data_ctl_flag_c = tctl%flag_tstep_ctl
!
      end function exit_time_data_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_control_time_step_items_c(blk_ptr, c_buf)
!
      use ctl_data_4_time_steps_IO
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(time_data_control), pointer :: tctl
!
      call c_f_pointer(blk_ptr, tctl)
      call read_control_time_step_items(tctl, c_buf)
!
      end subroutine read_control_time_step_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_time_steps_IO
