!>@file   ctl_block_node_boundary_IO.f90
!!@brief  module ctl_block_node_boundary_IO
!!
!!@author H. Matsui
!!@date Programmed in March, 2004
!
!> @brief Set initial data for spectrum dynamos
!!
!!@verbatim
!!      subroutine read_bc_4_node_ctl(hd_block, nbc_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(node_bc_control), intent(inout), target :: nbc_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_bc_4_node_ctl(nbc_ctl, c_buf)
!!        type(node_bc_control), intent(in) :: nbc_ctl
!!        integer(kind = kint), intent(inout) :: level
!!
!! ------------------------------------------------------------------
!!   example
!!
!!    begin bc_4_node (or boundary_condition)
!!!!!!  boundary condition for temperature  !!!!!!!!!!!!!!!!!!!!!!!!
!!  available type:  fixed, file
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array bc_temperature
!!        bc_temperature  fixed ICB  1.000
!!        bc_temperature  fixed CMB  0.000
!!      end array bc_temperature
!!!!!!  boundary condition for velocity  !!!!!!!!!!!!!!!!!!!!!!!!
!!  available type
!!     fix_x,  fix_y,  fix_z
!!     file_x, file_y, file_z
!!     rot_x,  rot_y,  rot_z
!!       (Note: set all compornents of the rotation vector!!)
!!     free_slip_sph
!!     specitial (you have to define the B.C. in source file)
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array bc_velocity
!!        bc_velocity  fix_x  ICB     0.000
!!        bc_velocity  fix_y  ICB     0.000
!!        bc_velocity  fix_z  ICB     0.000
!!        bc_velocity  fix_x  CMB     0.000
!!        bc_velocity  fix_y  CMB     0.000
!!        bc_velocity  fix_z  CMB     0.000
!!        bc_velocity  fix_z  equator 0.000
!!      end array bc_velocity
!!!!!!  boundary condition for pressure  !!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  available type:  fixed, file
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array bc_pressure
!!        bc_pressure  fixed Press  0.000
!!      end array bc_pressure
!!!!!!  boundary condition for dummy scalar  !!!!!!!!!!!!!!!!!!!!!!!
!!  available type:  fixed, file
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array bc_composition
!!        bc_composition fixed  Press  0.000
!!      end array bc_composition
!!!!!!  boundary condition for magnetic field  !!!!!!!!!!!!!!!!!!!!!
!!  available type
!!     fix_x,  fix_y,  fix_z
!!     file_x, file_y, file_z
!!     insulator (not recommend)
!!     sph
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array bc_magnetic_field
!!        bc_magnetic_field  fix_x  equator     0.000
!!        bc_magnetic_field  fix_y  equator     0.000
!!        bc_magnetic_field  fix_x  infinity     0.000
!!        bc_magnetic_field  fix_y  infinity     0.000
!!        bc_magnetic_field  fix_z  infinity     0.000
!!      end array bc_magnetic_field
!!!!!!  boundary condition for magnetic potential  !!!!!!!!!!!!!!!!!
!!  available type:  fixed, file, sph
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array bc_electric_potential
!!        bc_electric_potential fixed   Centre  0.000
!!        bc_electric_potential fixed  infinity  0.000
!!        bc_electric_potential fixed  equator   0.000
!!      end array bc_electric_potential
!!!!!!  boundary condition for vector potential  !!!!!!!!!!!!!!!!!!!
!!  available type
!!     fix_x,  fix_y,  fix_z
!!     file_x, file_y, file_z
!!     sph
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array bc_vector_potential
!!        bc_vector_potential fix_x   infinity  0.000
!!        bc_vector_potential fix_y   infinity  0.000
!!        bc_vector_potential fix_z   infinity  0.000
!!        bc_vector_potential insulate_shell   ICB  0.000
!!        bc_vector_potential insulate_shell   CMB 0.000
!!        bc_vector_potential fix_z   equator   0.000
!!      end array bc_vector_potential
!!!!!!  boundary condition for current density !!!!!!!!!!!!!!!!!!!!!
!!  available type
!!     fix_x,  fix_y,  fix_z
!!     file_x, file_y, file_z
!!     insulator (not recommend)
!!     sph
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array bc_current
!!        bc_current  fix_x  infinity     0.000
!!        bc_current  fix_y  infinity     0.000
!!        bc_current  fix_z  infinity     0.000
!!      end array bc_current
!!    end  bc_4_node (or boundary_condition)
!!
!! ------------------------------------------------------------------
!!@endverbatim
      module ctl_block_node_boundary_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_node_boundary
!
      implicit  none
!
      private :: read_bc_4_node_ctl_item_c
      private :: set_node_bc_ctl_flag_c
      private :: exit_node_bc_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_bc_4_node_ctl(hd_block, nbc_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(node_bc_control), intent(inout), target :: nbc_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(nbc_ctl), c_buf,     &
     &                             read_bc_4_node_ctl_item_c,           &
     &                             set_node_bc_ctl_flag_c,              &
     &                             exit_node_bc_ctl_flag_c)
!
      end subroutine read_bc_4_node_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_bc_4_node_ctl(nbc_ctl, c_buf)
!
      use t_read_control_elements
      use ctl_data_node_boundary_IO
      use write_control_elements
      use skip_comment_f
!
      type(node_bc_control), intent(in) :: nbc_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(nbc_ctl%flag_node_bc_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       nbc_ctl%block_name)
      call write_bc_4_node_ctl_item(nbc_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      nbc_ctl%block_name)
!
      end subroutine write_bc_4_node_ctl
!
! -----------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_node_bc_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(node_bc_control), pointer :: nbc_ctl
!
      call c_f_pointer(blk_ptr, nbc_ctl)
      nbc_ctl%flag_node_bc_ctl = flag
!
      end subroutine set_node_bc_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_node_bc_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(node_bc_control), pointer :: nbc_ctl
!
      call c_f_pointer(blk_ptr, nbc_ctl)
      exit_node_bc_ctl_flag_c = nbc_ctl%flag_node_bc_ctl
!
      end function exit_node_bc_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_bc_4_node_ctl_item_c(blk_ptr, c_buf)
!
      use ctl_data_node_boundary_IO
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(node_bc_control), pointer :: nbc_ctl
!
      call c_f_pointer(blk_ptr, nbc_ctl)
      call read_bc_4_node_ctl_item(nbc_ctl, c_buf)
!
      end subroutine read_bc_4_node_ctl_item_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_node_boundary_IO
