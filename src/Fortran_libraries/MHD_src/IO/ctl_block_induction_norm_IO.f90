!>@file   ctl_block_induction_norm_IO.f90
!!@brief  module ctl_block_induction_norm_IO
!!
!!@author H. Matsui
!!@date Programmed in March, 2004
!
!> @brief Set initial data for spectrum dynamos
!!
!!@verbatim
!!      subroutine read_induction_eq_ctl(hd_block, induct_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(induction_equation_control), intent(inout), target       &
!!     &                                           :: induct_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_induction_eq_ctl(induct_ctl, c_buf)
!!        type(induction_equation_control), intent(in) :: induct_ctl
!!        integer(kind = kint), intent(inout) :: level
!!
!!   --------------------------------------------------------------------
!! example
!!      begin induction
!!        array coef_4_magnetic_ctl
!!          coef_4_magnetic_ctl       One                        1.0  end
!!        end array
!!        array coef_4_mag_p_ctl
!!          coef_4_mag_p_ctl          One                        1.0  end
!!        end array
!!        array coef_4_m_diffuse_ctl
!!          coef_4_m_diffuse_ctl      magnetic_Prandtl_number   -1.0  end
!!        end array
!!        array coef_4_induction_ctl
!!          coef_4_induction_ctl      One                       -1.0  end
!!        end array
!!      end  induction
!!   --------------------------------------------------------------------
!!@endverbatim
      module ctl_block_induction_norm_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_induct_norm
!
      implicit  none
!
      private :: read_induction_eq_ctl_items_c
      private :: set_induction_norm_ctl_flag_c
      private :: exit_induction_norm_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_induction_eq_ctl(hd_block, induct_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(induction_equation_control), intent(inout), target           &
     &                                         :: induct_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(induct_ctl), c_buf,  &
     &                             read_induction_eq_ctl_items_c,       &
     &                             set_induction_norm_ctl_flag_c,       &
     &                             exit_induction_norm_ctl_flag_c)
!
      end subroutine read_induction_eq_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_induction_eq_ctl(induct_ctl, c_buf)
!
      use t_read_control_elements
      use write_control_elements
      use skip_comment_f
!
      type(induction_equation_control), intent(in) :: induct_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(induct_ctl%flag_induction_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       induct_ctl%block_name)
      call write_induction_eq_ctl_items(induct_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      induct_ctl%block_name)
!
      end subroutine write_induction_eq_ctl
!
! -----------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_induction_norm_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(induction_equation_control), pointer :: induct_ctl
!
      call c_f_pointer(blk_ptr, induct_ctl)
      induct_ctl%flag_induction_ctl = flag
!
      end subroutine set_induction_norm_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_induction_norm_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(induction_equation_control), pointer :: induct_ctl
!
      call c_f_pointer(blk_ptr, induct_ctl)
      exit_induction_norm_ctl_flag_c = induct_ctl%flag_induction_ctl
!
      end function exit_induction_norm_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_induction_eq_ctl_items_c(blk_ptr, c_buf)
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(induction_equation_control), pointer :: induct_ctl
!
      call c_f_pointer(blk_ptr, induct_ctl)
      call read_induction_eq_ctl_items(induct_ctl, c_buf)
!
      end subroutine read_induction_eq_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_induction_norm_IO
