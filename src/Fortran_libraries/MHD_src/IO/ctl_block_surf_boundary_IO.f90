!>@file   ctl_block_surf_boundary_IO.f90
!!@brief  module ctl_block_surf_boundary_IO
!!
!!@author H. Matsui
!!@date Programmed in March, 2004
!
!> @brief Set initial data for spectrum dynamos
!!
!!@verbatim
!!      subroutine read_bc_4_surf_ctl(hd_block, sbc_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(surf_bc_control), intent(inout), target :: sbc_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_bc_4_surf_ctl(sbc_ctl, c_buf)
!!        type(surf_bc_control), intent(in) :: sbc_ctl
!!        integer(kind = kint), intent(inout) :: level
!!
!! ------------------------------------------------------------------
!!   example
!!
!!    begin bc_4_surface
!!!!!  boundary condition for heat flux  !!!!!!!!!!!!!!!!!!!!!!!!!!
!!  available type:  fixed, file, SGS_commute
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array heat_flux_surf
!!        heat_flux_surf  fixed       outer  0.000  end
!!        heat_flux_surf  SGS_commute inner  0.000  end
!!      end array heat_flux_surf
!!!!!  boundary condition for torque  !!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  available type
!!     fix_x,  fix_y,  fix_z
!!     file_x, file_y, file_z
!!     normal_velocity
!!     free_shell_in, free_shell_out
!!     free_4_plane
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array velocity_surf
!!        velocity_surf  free_shell_in inner_surf   0.000  end
!!        velocity_surf  free_shell_out  outer_surf   0.000  end
!!      end array velocity_surf
!!!!!  boundary condition for pressure gradiend !!!!!!!!!!!!!!!!!!!
!!  available type:  inner_shell, outer_shell
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!       array pressure_surf
!!         pressure_surf   inner_shell inner_surf 0.000  end
!!         pressure_surf   outer_shell outer_surf 0.000  end
!!      end array pressure_surf
!!!!!!  boundary condition for gradientof magnetic field  !!!!!!!!!!
!!     fix_x,  fix_y,  fix_z
!!     insulate_in, insulate_out (not recommended)
!!     far_away                  (not used)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!       array magnetic_field_surf
!!          magnetic_field_surf  insulate_in  ICB_surf  0.000 end
!!          magnetic_field_surf  insulate_out CMB_surf  0.000 end
!!          magnetic_field_surf  far_away infinity_surf  0.000 end
!!      end array magnetic_field_surf
!!!!!  boundary condition for gradientof magnetic field  !!!!!!!!!!
!!     fix_x,  fix_y,  fix_z
!!     insulate_in, insulate_out (not recommended)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!       array vector_potential_surf
!!          vector_potential_surf  insulate_out CMB_surf  0.000 end
!!      end array vector_potential_surf
!!!!!  boundary condition for current density on surface  !!!!!!!!!!
!!     fix_x,  fix_y,  fix_z
!!     insulate_in,insulate_out (not recommended)
!!     far_away                  (not used)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!       array current_surf
!!          current_surf  insulate_in  ICB_surf  0.000 end
!!          current_surf  insulate_out CMB_surf  0.000 end
!!          current_surf  far_away infinity_surf  0.000 end
!!      end array current_surf
!!!!!  boundary condition for magnetic potential !!!!!!!!!!!!!!!!!
!!  available type:  fixed (not used), file (not used)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!       array electric_potential_surf
!!          electric_potential_surf  insulate_in  ICB_surf  0.000 end
!!          electric_potential_surf  insulate_out CMB_surf  0.000 end
!!          electric_potential_surf  far_away infinity_surf  0.000 end
!!      end array electric_potential_surf
!!!!!  boundary condition for dummy scalar !!!!!!!!!!!!!!!!!
!!  available type:  fixed_grad (not used), file_grad (not used)
!!                   fixed_field
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!       array composition_flux_surf
!!          composition_flux_surf  insulate_in  ICB_surf  0.000 end
!!          composition_flux_surf  insulate_out CMB_surf  0.000 end
!!          composition_flux_surf  far_away infinity_surf  0.000 end
!!      end array composition_flux_surf
!!!!!  boundary condition for infinity (obsolute) !!!!!!!!!!!!!!!!!
!!  available type:  fixed (not used), file (not used)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array infinity_surf
!!        infinity_surf  fixed infinity_surf  0.000  end
!!      end array infinity_surf
!!    end  bc_4_surface
!!
!! ------------------------------------------------------------------
!!@endverbatim
      module ctl_block_surf_boundary_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_surf_boundary
!
      implicit  none
!
      private :: read_bc_4_surf_bc_ctl_item_c
      private :: set_surf_bc_ctl_flag_c
      private :: exit_surf_bc_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_bc_4_surf_ctl(hd_block, sbc_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(surf_bc_control), intent(inout), target :: sbc_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(sbc_ctl), c_buf,     &
     &                             read_bc_4_surf_bc_ctl_item_c,        &
     &                             set_surf_bc_ctl_flag_c,              &
     &                             exit_surf_bc_ctl_flag_c)
!
      end subroutine read_bc_4_surf_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_bc_4_surf_ctl(sbc_ctl, c_buf)
!
      use t_read_control_elements
      use ctl_data_surf_boundary_IO
      use write_control_elements
      use skip_comment_f
!
      type(surf_bc_control), intent(in) :: sbc_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(sbc_ctl%flag_surf_bc_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       sbc_ctl%block_name)
      call write_bc_4_surf_bc_ctl_item(sbc_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      sbc_ctl%block_name)
!
      end subroutine write_bc_4_surf_ctl
!
! -----------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_surf_bc_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(surf_bc_control), pointer :: sbc_ctl
!
      call c_f_pointer(blk_ptr, sbc_ctl)
      sbc_ctl%flag_surf_bc_ctl = flag
!
      end subroutine set_surf_bc_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_surf_bc_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(surf_bc_control), pointer :: sbc_ctl
!
      call c_f_pointer(blk_ptr, sbc_ctl)
      exit_surf_bc_ctl_flag_c = sbc_ctl%flag_surf_bc_ctl
!
      end function exit_surf_bc_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_bc_4_surf_bc_ctl_item_c(blk_ptr, c_buf)
!
      use ctl_data_surf_boundary_IO
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(surf_bc_control), pointer :: sbc_ctl
!
      call c_f_pointer(blk_ptr, sbc_ctl)
      call read_bc_4_surf_bc_ctl_item(sbc_ctl, c_buf)
!
      end subroutine read_bc_4_surf_bc_ctl_item_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_surf_boundary_IO
