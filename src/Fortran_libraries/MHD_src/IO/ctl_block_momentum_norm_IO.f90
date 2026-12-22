!>@file   ctl_block_momentum_norm_IO.f90
!!@brief  module ctl_block_momentum_norm_IO
!!
!!@author H. Matsui
!!@date Programmed in March, 2004
!
!> @brief Set initial data for spectrum dynamos
!!
!!@verbatim
!!      subroutine read_momentum_eq_ctl(hd_block, mom_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(momentum_equation_control), intent(inout), target       &
!!     &                                           :: mom_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_momentum_eq_ctl(mom_ctl, c_buf)
!!        type(momentum_equation_control), intent(in) :: mom_ctl
!!        integer(kind = kint), intent(inout) :: level
!!
!!   --------------------------------------------------------------------
!! example of control block
!!
!!  begin momentum
!!    array coef_4_velocity_ctl
!!      coef_4_velocity_ctl          One                        1.0
!!    end array coef_4_velocity_ctl
!!    array coef_4_press_ctl
!!      coef_4_press_ctl             Ekman_number              -1.0
!!    end array coef_4_press_ctl
!!    array coef_4_v_diffuse_ctl
!!      coef_4_v_diffuse_ctl         One                        1.0
!!    end array coef_4_v_diffuse_ctl
!!    array coef_4_thermal_buoyancy_ctl
!!      coef_4_thermal_buoyancy_ctl  Radial_parameter           1.0
!!      coef_4_thermal_buoyancy_ctl  modified_Rayleigh_number   1.0
!!      coef_4_thermal_buoyancy_ctl  Ekman_number              -1.0
!!    end array coef_4_thermal_buoyancy_ctl
!!    array coef_4_Coriolis_ctl
!!      coef_4_Coriolis_ctl          Two                        1.0
!!      coef_4_Coriolis_ctl          Ekman_number              -1.0
!!    end array coef_4_Coriolis_ctl
!!    array coef_4_Lorentz_ctl
!!      coef_4_Lorentz_ctl           magnetic_Prandtl_number   -1.0
!!      coef_4_Lorentz_ctl           Ekman_number              -1.0
!!    end array coef_4_Lorentz_ctl
!!    array coef_4_composit_buoyancy_ctl
!!      coef_4_composit_buoyancy_ctl  Radial_parameter           1.0
!!      coef_4_composit_buoyancy_ctl  Composite_Rayleigh_number  1.0
!!      coef_4_composit_buoyancy_ctl  Ekman_number              -1.0
!!    end array coef_4_composit_buoyancy_ctl
!!  end  momentum
!!   --------------------------------------------------------------------
!!@endverbatim
      module ctl_block_momentum_norm_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_momentum_norm
!
      implicit  none
!
      private :: read_momentum_eq_ctl_items_c
      private :: set_momentum_norm_ctl_flag_c
      private :: exit_momentum_norm_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_momentum_eq_ctl(hd_block, mom_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(momentum_equation_control), intent(inout), target           &
     &                                         :: mom_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(mom_ctl), c_buf,     &
     &                             read_momentum_eq_ctl_items_c,        &
     &                             set_momentum_norm_ctl_flag_c,        &
     &                             exit_momentum_norm_ctl_flag_c)
!
      end subroutine read_momentum_eq_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_momentum_eq_ctl(mom_ctl, c_buf)
!
      use t_read_control_elements
      use write_control_elements
      use skip_comment_f
!
      type(momentum_equation_control), intent(in) :: mom_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(mom_ctl%flag_momentum_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       mom_ctl%block_name)
      call write_momentum_eq_ctl_items(mom_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      mom_ctl%block_name)
!
      end subroutine write_momentum_eq_ctl
!
! -----------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_momentum_norm_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(momentum_equation_control), pointer :: mom_ctl
!
      call c_f_pointer(blk_ptr, mom_ctl)
      mom_ctl%flag_momentum_ctl = flag
!
      end subroutine set_momentum_norm_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_momentum_norm_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(momentum_equation_control), pointer :: mom_ctl
!
      call c_f_pointer(blk_ptr, mom_ctl)
      exit_momentum_norm_ctl_flag_c = mom_ctl%flag_momentum_ctl
!
      end function exit_momentum_norm_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_momentum_eq_ctl_items_c(blk_ptr, c_buf)
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(momentum_equation_control), pointer :: mom_ctl
!
      call c_f_pointer(blk_ptr, mom_ctl)
      call read_momentum_eq_ctl_items(mom_ctl, c_buf)
!
      end subroutine read_momentum_eq_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_momentum_norm_IO
