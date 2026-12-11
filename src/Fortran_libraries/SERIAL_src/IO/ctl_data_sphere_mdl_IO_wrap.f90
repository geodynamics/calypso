!>@file   ctl_data_sphere_mdl_IO_wrap.f90
!!        module ctl_data_sphere_mdl_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control data for resolutions of spherical shell
!!
!!@verbatim
!!      subroutine sel_read_ctl_file_shell_define(id_control, hd_block, &
!!     &                                          file_name, spctl,     &
!!     &                                          c_buf, error_file)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(sphere_data_control), intent(inout), target :: spctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!      subroutine read_ctl_file_shell_define(id_control, file_name,    &
!!     &                                      hd_block, spctl)
!!      subroutine read_control_shell_define(id_control, hd_block,      &
!!     &                                     spctl, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(sphere_data_control), intent(inout) :: spctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_file_shell_define(id_control, hd_block,&
!!     &                                        file_name, spctl, c_buf)
!!      subroutine write_ctl_file_shell_define(id_control, file_name,   &
!!     &                                       spctl)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(sphere_data_control), intent(inout), target :: spctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!  begin shell_define_ctl
!!! ----------------------------------------------------------------
!!!   sph_center_coef_ctl:  grid type for spherical harmonics data
!!!         no_pole:      Coefficients on spherical shell only
!!!         with_center:  Add center
!!!   sph_grid_type_ctl:  grid type for mesh data
!!!         no_pole:      Gaussian points only
!!!         with_pole:    Add pole grids
!!!         with_center:  Add center
!!! ----------------------------------------------------------------
!!
!!    sph_center_coef_ctl       no_pole
!!    sph_grid_type_ctl         no_pole
!!    truncation_level_ctl     4
!!    longitude_symmetry_ctl   2
!!    ngrid_meridonal_ctl     12
!!    ngrid_zonal_ctl         24
!!
!!   radial_grid_type_ctl:  Definition for radial grid   
!!         explicit:        Set each radial grid explicitly
!!         Chebyshev:       Set Chebyshev collocation points
!!         equi_distance:   Set equi-diatance grid
!!
!!    radial_grid_type_ctl   explicit
!!    array r_layer       4
!!      r_layer    1  0.3584615384615
!!      r_layer    2  0.5384615384615     ICB
!!      r_layer    3  1.038461538462      Mid
!!      r_layer    4  1.538461538462      CMB
!!    end array r_layer
!!
!!    radial_grid_type_ctl   Chebyshev
!!    num_fluid_grid_ctl      10
!!    increment_of_chebyshev   2
!!
!!    fluid_core_size_ctl   1.0
!!    ICB_to_CMB_ratio_ctl  0.35
!!    Min_radius_ctl      0.0
!!    ICB_radius_ctl      0.5384615384615
!!    CMB_radius_ctl      1.538461538462
!!    Max_radius_ctl      2.0
!!
!!    array add_external_layer
!!      add_external_layer      2.815
!!      add_external_layer      2.825
!!    end array add_external_layer
!!
!!    array boundaries_ctl
!!      boundaries_ctl  to_Center   1
!!      boundaries_ctl  ICB         2
!!      boundaries_ctl  CMB         4
!!    end array  boundaries_ctl
!!
!!
!!    num_radial_layering_ctl        10
!!    num_meridional_layering_ctl    10
!!
!!    array radial_layering_ctl        2
!!      radial_layering_ctl          1   8
!!      radial_layering_ctl          8  15
!!    end array radial_layering_ctl
!!
!!    array meridional_layering_ctl        2
!!      meridional_layering_ctl          1   6
!!      meridional_layering_ctl          6  13
!!    end array meridional_layering_ctl
!!  end shell_define_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_sphere_mdl_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use t_ctl_data_4_sphere_model
!
      implicit  none
!
      private :: set_sphere_data_ctl_flag_c
      private :: exit_sphere_data_ctl_flag_c
      private :: read_control_shell_items_c
      private :: write_control_shell_define_c
      private :: init_shell_define_ctl_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_shell_define(id_control, hd_block,   &
     &                                          file_name, spctl,       &
     &                                          c_buf, error_file)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(sphere_data_control), intent(inout), target :: spctl
      type(buffer_for_control), intent(inout)  :: c_buf
      logical, intent(inout) :: error_file
!
!
      call select_read_control_block(id_control, hd_block, file_name,   &
     &                               c_loc(spctl), c_buf, error_file,   &
     &                               read_control_shell_items_c,        &
     &                               init_shell_define_ctl_c,           &
     &                               set_sphere_data_ctl_flag_c,        &
     &                               exit_sphere_data_ctl_flag_c)
!
      end subroutine sel_read_ctl_file_shell_define
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_shell_define(id_control, file_name,      &
     &                                      hd_block, spctl)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(sphere_data_control), intent(inout), target :: spctl
!
!
      call read_control_file(id_control, file_name,                     &
     &                       hd_block, c_loc(spctl),                    &
     &                       read_control_shell_items_c,                &
     &                       init_shell_define_ctl_c,                   &
     &                       set_sphere_data_ctl_flag_c,                &
     &                       exit_sphere_data_ctl_flag_c)
!
      end subroutine read_ctl_file_shell_define
!
!  ---------------------------------------------------------------------
!
      subroutine read_control_shell_define(id_control, hd_block,        &
     &                                     spctl, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(sphere_data_control), intent(inout), target :: spctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(id_control, hd_block,                &
     &                             c_loc(spctl), c_buf,                 &
     &                             read_control_shell_items_c,          &
     &                             set_sphere_data_ctl_flag_c,          &
     &                             exit_sphere_data_ctl_flag_c)
!
      end subroutine read_control_shell_define
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_file_shell_define(id_control, hd_block,  &
     &                                        file_name, spctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(sphere_data_control), intent(in), target :: spctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(id_control, hd_block, file_name,   &
    &                                c_loc(spctl), c_buf,               &
    &                                write_control_shell_define_c)
!
      end subroutine sel_write_ctl_file_shell_define
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_shell_define(id_control, file_name,     &
     &                                       spctl)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      type(sphere_data_control), intent(in), target :: spctl
!
!
      call write_control_file(id_control, file_name, c_loc(spctl),      &
     &                        write_control_shell_define_c)
!
      end subroutine write_ctl_file_shell_define
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_sphere_data_ctl_flag_c(flag, c_spctl)
!
      logical, intent(in) :: flag
      type(c_ptr) :: c_spctl
!
      type(sphere_data_control), pointer :: spctl
!
      call c_f_pointer(c_spctl, spctl)
      spctl%flag_shell_def = flag
!
      end subroutine set_sphere_data_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_sphere_data_ctl_flag_c(c_spctl)
!
      type(c_ptr) :: c_spctl
      type(sphere_data_control), pointer :: spctl
!
      call c_f_pointer(c_spctl, spctl)
      exit_sphere_data_ctl_flag_c = spctl%flag_shell_def
!
      end function exit_sphere_data_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_control_shell_items_c(id_control,                 &
     &                                      c_spctl, c_buf)
!
      use ctl_data_sphere_model_IO
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: c_spctl
!
      type(sphere_data_control), pointer :: spctl
!
      call c_f_pointer(c_spctl, spctl)
      call read_control_shell_items(id_control, spctl, c_buf)
!
      end subroutine read_control_shell_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_control_shell_define_c(id_control,               &
     &                                        c_spctl, c_buf)
!
      use ctl_data_sphere_model_IO
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: c_spctl
!
      type(sphere_data_control), pointer :: spctl
!
      call c_f_pointer(c_spctl, spctl)
      call write_control_shell_define(id_control, spctl, c_buf%level)
!
      end subroutine write_control_shell_define_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_shell_define_ctl_c(hd_block, c_spctl)
!
      use ctl_data_sphere_model_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: c_spctl
!
      type(sphere_data_control), pointer :: spctl
!
      call c_f_pointer(c_spctl, spctl)
      call init_ctl_shell_define_label(hd_block, spctl)
!
      end subroutine init_shell_define_ctl_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_sphere_mdl_IO_wrap
