!>@file   ctl_block_termal_norm_IO.f90
!!@brief  module ctl_block_termal_norm_IO
!!
!!@author H. Matsui
!!@date Programmed in March, 2004
!
!> @brief Set initial data for spectrum dynamos
!!
!!@verbatim
!!      subroutine read_thermal_eq_ctl(hd_block, heat_ctl, c_buf)
!!      subroutine read_composition_eq_ctl(hd_block, heat_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(heat_equation_control), intent(inout), target :: heat_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_advection_eq_ctl(heat_ctl, c_buf)
!!        type(heat_equation_control), intent(in) :: heat_ctl
!!        integer(kind = kint), intent(inout) :: level
!!
!!   --------------------------------------------------------------------
!! example of control block
!!
!!      begin thermal
!!        array coef_4_termal_ctl
!!          coef_4_termal_ctl            One                   1.0
!!        end array coef_4_termal_ctl
!!
!!        array coef_4_t_diffuse_ctl
!!          coef_4_t_diffuse_ctl         Prandtl_number       -1.0
!!        end array coef_4_t_diffuse_ctl
!!
!!        array coef_4_heat_source_ctl
!!          coef_4_heat_source_ctl       One                   1.0
!!        end array coef_4_heat_source_ctl
!!      end  thermal
!!
!!   --------------------------------------------------------------------
!! example of control block
!!
!!     begin composition
!!        array coef_4_composition_ctl
!!          coef_4_composition_ctl           One       1.0
!!        end array coef_4_composition_ctl
!!
!!        array coef_4_c_diffuse_ctl
!!          coef_4_c_diffuse_ctl    Composite_Prandtl_number  -1.0
!!        end array coef_4_c_diffuse_ctl
!!
!!        array coef_4_light_source_ctl
!!          coef_4_light_source_ctl     One                    1.0
!!        end array coef_4_light_source_ctl
!!      end  composition
!!
!!   --------------------------------------------------------------------
!!@endverbatim
      module ctl_block_termal_norm_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_termal_norm
!
      implicit  none
!
      private :: read_thermal_ctl_items_c
      private :: read_composition_eq_ctl_items_c
      private :: set_advection_norm_ctl_flag_c
      private :: exit_advection_norm_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_thermal_eq_ctl(hd_block, heat_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(heat_equation_control), intent(inout), target :: heat_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(heat_ctl), c_buf,    &
     &                             read_thermal_ctl_items_c,            &
     &                             set_advection_norm_ctl_flag_c,       &
     &                             exit_advection_norm_ctl_flag_c)
!
      end subroutine read_thermal_eq_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine read_composition_eq_ctl(hd_block, heat_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(heat_equation_control), intent(inout), target :: heat_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(heat_ctl), c_buf,    &
     &                             read_composition_eq_ctl_items_c,     &
     &                             set_advection_norm_ctl_flag_c,       &
     &                             exit_advection_norm_ctl_flag_c)
!
      end subroutine read_composition_eq_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_advection_eq_ctl(heat_ctl, c_buf)
!
      use t_read_control_elements
      use write_control_elements
      use skip_comment_f
!
      type(heat_equation_control), intent(in) :: heat_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(heat_ctl%flag_diff_adv_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       heat_ctl%block_name)
      call write_advection_eq_ctl_items(heat_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      heat_ctl%block_name)
!
      end subroutine write_advection_eq_ctl
!
! -----------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_advection_norm_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(heat_equation_control), pointer :: heat_ctl
!
      call c_f_pointer(blk_ptr, heat_ctl)
      heat_ctl%flag_diff_adv_ctl = flag
!
      end subroutine set_advection_norm_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_advection_norm_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(heat_equation_control), pointer :: heat_ctl
!
      call c_f_pointer(blk_ptr, heat_ctl)
      exit_advection_norm_ctl_flag_c = heat_ctl%flag_diff_adv_ctl
!
      end function exit_advection_norm_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_thermal_ctl_items_c(blk_ptr, c_buf)
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(heat_equation_control), pointer :: heat_ctl
!
      call c_f_pointer(blk_ptr, heat_ctl)
      call read_thermal_ctl_items(heat_ctl, c_buf)
!
      end subroutine read_thermal_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_composition_eq_ctl_items_c(blk_ptr, c_buf)
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(heat_equation_control), pointer :: heat_ctl
!
      call c_f_pointer(blk_ptr, heat_ctl)
      call read_composition_eq_ctl_items(heat_ctl, c_buf)
!
      end subroutine read_composition_eq_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_termal_norm_IO
