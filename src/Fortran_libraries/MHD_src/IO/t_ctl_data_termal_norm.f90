!>@file   t_ctl_data_termal_norm.f90
!!@brief  module t_ctl_data_termal_norm
!!
!!@author H. Matsui
!!@date Programmed in March. 2006
!!@date Modified in July, 2013
!
!>@brief  Thermal equation parameters to read
!!
!!@verbatim
!!      subroutine init_thermal_ctl_label(hd_block, heat_ctl)
!!      subroutine read_thermal_ctl_items(heat_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(heat_equation_control), intent(inout) :: heat_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine init_composition_eq_ctl_label(hd_block, comp_ctl)
!!      subroutine read_composition_eq_ctl_items(comp_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(heat_equation_control), intent(inout) :: comp_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine write_advection_eq_ctl_items(scalar_ctl, c_buf)
!!        type(heat_equation_control), intent(in) :: scalar_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine dealloc_thermal_ctl(heat_ctl)
!!        type(heat_equation_control), intent(inout) :: heat_ctl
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
!
      module t_ctl_data_termal_norm
!
      use m_precision
      use m_machine_parameter
      use t_control_array_charareal
!
      implicit  none
!
!
!>      Structure for coefficients of heat and composition equation
      type heat_equation_control
!>        Block name
        character(len=kchara) :: block_name = 'scalar'
!>        Structure for number and power to construct heat flux
!!@n        coef_4_adv_flux%c_tbl:  Name of number 
!!@n        coef_4_adv_flux%vect:   Power of the number
        type(ctl_array_cr) :: coef_4_adv_flux
!
!>        Structure for number and power to construct thermal diffusion
!!@n        coef_4_diffuse%c_tbl:  Name of number 
!!@n        coef_4_diffuse%vect:   Power of the number
        type(ctl_array_cr) :: coef_4_diffuse
!
!>        Structure for number and power to construct heat source
!!@n        coef_4_source%c_tbl:  Name of number 
!!@n        coef_4_source%vect:   Power of the number
        type(ctl_array_cr) :: coef_4_source
!
        logical :: flag_diff_adv_ctl = .FALSE.
      end type heat_equation_control
!
!   5th level for coefs for thermal
!
      character(len=kchara), parameter, private                         &
     &         :: hd_n_thermal = 'coef_4_termal_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_n_t_diff =  'coef_4_t_diffuse_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_n_h_src =  'coef_4_heat_source_ctl'
!
!   5th level for coefs for compositional scalar
!
      character(len=kchara), parameter, private                         &
     &         :: hd_n_dscalar =  'coef_4_composition_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_n_dsc_diff = 'coef_4_c_diffuse_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_n_dsc_src =    'coef_4_light_source_ctl'
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine init_thermal_ctl_label(hd_block, heat_ctl)
      character(len=kchara), intent(in) :: hd_block
      type(heat_equation_control), intent(inout) :: heat_ctl
!
      heat_ctl%block_name = trim(hd_block)
      call init_c_r_ctl_array_label(hd_n_thermal,                       &
     &                              heat_ctl%coef_4_adv_flux)
      call init_c_r_ctl_array_label(hd_n_t_diff,                        &
     &                              heat_ctl%coef_4_diffuse)
      call init_c_r_ctl_array_label(hd_n_h_src,                         &
     &                              heat_ctl%coef_4_source)
!
      end subroutine init_thermal_ctl_label
!
! -----------------------------------------------------------------------
!
      subroutine read_thermal_ctl_items(heat_ctl, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
!
      type(heat_equation_control), intent(inout) :: heat_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_array_c_r(c_buf%id_file, hd_n_thermal,          &
     &                            heat_ctl%coef_4_adv_flux, c_buf)
      call read_control_array_c_r(c_buf%id_file, hd_n_t_diff,           &
     &                            heat_ctl%coef_4_diffuse, c_buf)
      call read_control_array_c_r(c_buf%id_file, hd_n_h_src,            &
     &                            heat_ctl%coef_4_source, c_buf)
!
      end subroutine read_thermal_ctl_items
!
! -----------------------------------------------------------------------
!
      subroutine init_composition_eq_ctl_label(hd_block, comp_ctl)
      character(len=kchara), intent(in) :: hd_block
      type(heat_equation_control), intent(inout) :: comp_ctl
!
      comp_ctl%block_name = trim(hd_block)
      call init_c_r_ctl_array_label(hd_n_dscalar,                       &
     &                              comp_ctl%coef_4_adv_flux)
      call init_c_r_ctl_array_label(hd_n_dsc_diff,                      &
     &                              comp_ctl%coef_4_diffuse)
      call init_c_r_ctl_array_label(hd_n_dsc_src,                       &
     &                              comp_ctl%coef_4_source)
!
      end subroutine init_composition_eq_ctl_label
!
!   --------------------------------------------------------------------
!
      subroutine read_composition_eq_ctl_items(comp_ctl, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
!
      type(heat_equation_control), intent(inout) :: comp_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_array_c_r(c_buf%id_file, hd_n_dscalar,          &
     &                            comp_ctl%coef_4_adv_flux, c_buf)
      call read_control_array_c_r(c_buf%id_file, hd_n_dsc_diff,         &
     &                            comp_ctl%coef_4_diffuse, c_buf)
      call read_control_array_c_r(c_buf%id_file, hd_n_dsc_src,          &
     &                            comp_ctl%coef_4_source, c_buf)
!
      end subroutine read_composition_eq_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine write_advection_eq_ctl_items(scalar_ctl, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
      use write_control_elements
!
      type(heat_equation_control), intent(in) :: scalar_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call write_control_array_c_r(c_buf%id_file, c_buf%level,          &
     &                             scalar_ctl%coef_4_adv_flux)
      call write_control_array_c_r(c_buf%id_file, c_buf%level,          &
     &                             scalar_ctl%coef_4_diffuse)
      call write_control_array_c_r(c_buf%id_file, c_buf%level,          &
     &                             scalar_ctl%coef_4_source)
!
      end subroutine write_advection_eq_ctl_items
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine dealloc_thermal_ctl(heat_ctl)
!
      type(heat_equation_control), intent(inout) :: heat_ctl
!
!
      call dealloc_control_array_c_r(heat_ctl%coef_4_adv_flux)
      call dealloc_control_array_c_r(heat_ctl%coef_4_diffuse)
      call dealloc_control_array_c_r(heat_ctl%coef_4_source)
      heat_ctl%flag_diff_adv_ctl = .FALSE.
!
      end subroutine dealloc_thermal_ctl
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_termal_norm
