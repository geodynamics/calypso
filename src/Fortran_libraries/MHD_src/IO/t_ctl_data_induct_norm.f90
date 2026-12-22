!>@file   t_ctl_data_induct_norm.f90
!!@brief  module t_ctl_data_induct_norm
!!
!!@author H. Matsui
!>@brief   Control read induction term
!!@date   programmed by H.Matsui and H.Okuda
!!@n                                    on July 2000 (ver 1.1)
!!@n        Modified by H. Matsui on Merch, 2006
!!
!!@verbatim
!!      subroutine init_induction_ctl_label(hd_block, induct_ctl)
!!      subroutine read_induction_eq_ctl_items(induct_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(induction_equation_control), intent(inout) :: induct_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_induction_eq_ctl_items(induct_ctl, c_buf)
!!        type(induction_equation_control), intent(in) :: induct_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine dealloc_induction_ctl(induct_ctl)
!!        type(induction_equation_control), intent(inout) :: induct_ctl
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
!
      module t_ctl_data_induct_norm
!
      use m_precision
      use m_machine_parameter
      use t_control_array_charareal
!
      implicit  none
!
!
!>      Structure for coefficients of magnetic induction equation
      type induction_equation_control
!>        Block name
        character(len=kchara) :: block_name = 'induction'
!>        Structure for number and power to construct
!!               evolution of magnetic field term
!!@n        coef_4_magne_evo%c_tbl:  Name of number 
!!@n        coef_4_magne_evo%vect:   Power of the number
        type(ctl_array_cr) :: coef_4_magne_evo
!
!>        Structure for number and power to construct
!!               magnetic diffusion term
!!@n        coef_4_mag_diffuse%c_tbl:  Name of number 
!!@n        coef_4_mag_diffuse%vect:   Power of the number
        type(ctl_array_cr) :: coef_4_mag_diffuse
!
!>        Structure for number and power to construct
!!               gradient of potenrial
!!@n        coef_4_mag_potential%c_tbl:  Name of number 
!!@n        coef_4_mag_potential%vect:   Power of the number
        type(ctl_array_cr) :: coef_4_mag_potential
!
!>        Structure for number and power to construct magnetic induction
!!@n        coef_4_induction%c_tbl:  Name of number 
!!@n        coef_4_induction%vect:   Power of the number
        type(ctl_array_cr) :: coef_4_induction
!
        logical :: flag_induction_ctl = .FALSE.
      end type induction_equation_control
!
!   5th level for coefs for induction
!
      character(len=kchara) :: hd_n_magne =  'coef_4_magnetic_ctl'
      character(len=kchara) :: hd_n_mag_p =  'coef_4_mag_p_ctl'
      character(len=kchara) :: hd_n_m_diff = 'coef_4_m_diffuse_ctl'
      character(len=kchara) :: hd_n_induct = 'coef_4_induction_ctl'
!
      private :: hd_n_magne, hd_n_mag_p
      private :: hd_n_m_diff, hd_n_induct
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_induction_eq_ctl_items(induct_ctl, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
!
      type(induction_equation_control), intent(inout) :: induct_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_array_c_r(c_buf%id_file, hd_n_magne,            &
     &                          induct_ctl%coef_4_magne_evo, c_buf)
      call read_control_array_c_r(c_buf%id_file, hd_n_mag_p,            &
     &                          induct_ctl%coef_4_mag_potential, c_buf)
      call read_control_array_c_r(c_buf%id_file, hd_n_m_diff,           &
     &                          induct_ctl%coef_4_mag_diffuse, c_buf)
      call read_control_array_c_r(c_buf%id_file, hd_n_induct,           &
     &                          induct_ctl%coef_4_induction, c_buf)
!
      end subroutine read_induction_eq_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine write_induction_eq_ctl_items(induct_ctl, c_buf)
!
      use t_read_control_elements
      use write_control_elements
      use skip_comment_f
!
      type(induction_equation_control), intent(in) :: induct_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call write_control_array_c_r(c_buf%id_file, c_buf%level,          &
     &                             induct_ctl%coef_4_magne_evo)
      call write_control_array_c_r(c_buf%id_file, c_buf%level,          &
     &                             induct_ctl%coef_4_mag_potential)
      call write_control_array_c_r(c_buf%id_file, c_buf%level,          &
     &                             induct_ctl%coef_4_mag_diffuse)
      call write_control_array_c_r(c_buf%id_file, c_buf%level,          &
     &                             induct_ctl%coef_4_induction)
!
      end subroutine write_induction_eq_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine init_induction_ctl_label(hd_block, induct_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(induction_equation_control), intent(inout) :: induct_ctl
!
      induct_ctl%block_name = trim(hd_block)
!
        call init_c_r_ctl_array_label                                   &
     &     (hd_n_magne, induct_ctl%coef_4_magne_evo)
        call init_c_r_ctl_array_label                                   &
     &     (hd_n_mag_p, induct_ctl%coef_4_mag_potential)
        call init_c_r_ctl_array_label                                   &
     &     (hd_n_m_diff, induct_ctl%coef_4_mag_diffuse)
        call init_c_r_ctl_array_label                                   &
     &     (hd_n_induct, induct_ctl%coef_4_induction)
!
      end subroutine init_induction_ctl_label
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_induction_ctl(induct_ctl)
!
      type(induction_equation_control), intent(inout) :: induct_ctl
!
!
      call dealloc_control_array_c_r(induct_ctl%coef_4_magne_evo)
      call dealloc_control_array_c_r(induct_ctl%coef_4_mag_potential)
      call dealloc_control_array_c_r(induct_ctl%coef_4_mag_diffuse)
      call dealloc_control_array_c_r(induct_ctl%coef_4_induction)
!
      induct_ctl%flag_induction_ctl = .FALSE.
!
      end subroutine dealloc_induction_ctl
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_induct_norm
