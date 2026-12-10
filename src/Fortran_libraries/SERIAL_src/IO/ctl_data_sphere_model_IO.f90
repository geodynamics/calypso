!>@file   ctl_data_sphere_model_IO.f90
!!        module ctl_data_sphere_model_IO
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
!!      subroutine set_sphere_data_ctl_flag_c(flag, c_spctl)
!!      logical function exit_sphere_data_ctl_flag_c(c_spctl)
!!      subroutine read_control_shell_items_c(id_control,               &
!!     &                                      c_spctl, c_buf)
!!      subroutine write_control_shell_define_c(id_control,             &
!!     &                                        c_spctl, c_buf)
!!      subroutine init_shell_define_ctl_c(hd_block, c_spctl)
!!        logical, intent(in) :: flag
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        type(c_ptr) :: c_spctl
!!
!!      subroutine init_ctl_shell_define_label(hd_block, spctl)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sphere_data_control), intent(inout) :: spctl
!!      subroutine write_control_shell_define(id_control, spctl, level)
!!        integer(kind = kint), intent(in) :: id_control
!!        type(sphere_data_control), intent(in) :: spctl
!!        integer(kind = kint), intent(inout) :: level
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
      module ctl_data_sphere_model_IO
!
      use iso_c_binding
!
      use m_precision
      use t_control_array_character
      use t_control_array_real
      use t_control_array_integer
      use t_control_array_charaint
      use t_control_array_integer2
      use t_control_array_intreal
      use t_ctl_data_4_sphere_model
      use t_read_control_elements
!
      implicit  none
!
!   labels of shell define
!
      character(len=kchara), parameter, private                         &
     &      ::  hd_numlayer_shell =     'r_layer'
!
      character(len=kchara), parameter, private                         &
     &      ::  hd_ntheta_shell = 'ngrid_meridonal_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_nphi_shell =   'ngrid_zonal_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_sph_truncate = 'truncation_level_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_phi_symmetry = 'longitude_symmetry_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_sph_ctr_type = 'sph_center_coef_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_sph_g_type =   'sph_grid_type_ctl'
!
      character(len=kchara), parameter, private                         &
     &      ::  hd_r_grid_type = 'radial_grid_type_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_n_fluid_grid = 'num_fluid_grid_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_cheby_increment = 'increment_of_chebyshev'
      character(len=kchara), parameter, private                         &
     &      ::  hd_Min_radius =  'Min_radius_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_ICB_radius =  'ICB_radius_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_CMB_radius =  'CMB_radius_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_Max_radius =  'Max_radius_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_shell_size =  'fluid_core_size_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_shell_ratio = 'ICB_to_CMB_ratio_ctl'
!
      character(len=kchara), parameter, private                         &
     &      ::  hd_add_external_layer = 'add_external_layer'
!
      character(len=kchara), parameter, private                         &
     &      ::  hd_bc_sph = 'boundaries_ctl'
!
      character(len=kchara), parameter, private                         &
     &      ::  hd_num_radial_grp = 'num_radial_layering_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_num_med_grp =    'num_meridional_layering_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_list_radial_grp = 'radial_layering_ctl'
      character(len=kchara), parameter, private                         &
     &      ::  hd_list_med_grp = 'meridional_layering_ctl'
!
!!    Deprecated flags
!
      character(len=kchara), parameter, private                         &
     &      ::  hd_sph_ctl_type =   'sph_coef_type_ctl'
!
      private :: read_control_shell_items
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
      call select_read_control_block(id_control, hd_block, file_name,  &
     &                               c_loc(spctl), c_buf, error_file,  &
     &                               read_control_shell_items_c,       &
     &                               init_shell_define_ctl_c,          &
     &                               set_sphere_data_ctl_flag_c,       &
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
!  ---------------------------------------------------------------------
!
      subroutine read_control_shell_items(id_control, spctl, c_buf)
!
      use m_machine_parameter
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
!
      type(sphere_data_control), intent(inout) :: spctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_array_i_r(id_control, hd_numlayer_shell,        &
     &                            spctl%radius_ctl, c_buf)
      call read_control_array_c_i(id_control, hd_bc_sph,                &
     &                            spctl%radial_grp_ctl, c_buf)
      call read_control_array_r1(id_control, hd_add_external_layer,     &
     &                           spctl%add_ext_layer_ctl, c_buf)
!
!
      call read_chara_ctl_type(c_buf, hd_sph_ctr_type,                  &
     &                         spctl%sph_coef_type_ctl)
      call read_chara_ctl_type(c_buf, hd_sph_ctl_type,                  &
     &                         spctl%sph_coef_type_ctl)
!
      call read_chara_ctl_type(c_buf, hd_sph_g_type,                    &
     &                         spctl%sph_grid_type_ctl)
      call read_chara_ctl_type(c_buf, hd_r_grid_type,                   &
     &                         spctl%radial_grid_type_ctl)
!
      call read_integer_ctl_type(c_buf, hd_phi_symmetry,                &
     &                           spctl%phi_symmetry_ctl)
      call read_integer_ctl_type(c_buf, hd_sph_truncate,                &
     &                           spctl%ltr_ctl)
      call read_integer_ctl_type(c_buf, hd_ntheta_shell,                &
     &                           spctl%ngrid_elevation_ctl)
      call read_integer_ctl_type(c_buf, hd_nphi_shell,                  &
     &                           spctl%ngrid_azimuth_ctl)
!
      call read_integer_ctl_type(c_buf, hd_n_fluid_grid,                &
     &                           spctl%num_fluid_grid_ctl)
      call read_integer_ctl_type(c_buf, hd_cheby_increment,             &
     &                           spctl%increment_cheby_ctl)
!
!
      call read_real_ctl_type(c_buf, hd_Min_radius,                     &
     &                        spctl%Min_radius_ctl)
      call read_real_ctl_type(c_buf, hd_ICB_radius,                     &
     &                        spctl%ICB_radius_ctl)
      call read_real_ctl_type(c_buf, hd_CMB_radius,                     &
     &                        spctl%CMB_radius_ctl)
      call read_real_ctl_type(c_buf, hd_Max_radius,                     &
     &                        spctl%Max_radius_ctl)
!
      call read_real_ctl_type(c_buf, hd_shell_size,                     &
     &                        spctl%fluid_core_size_ctl)
      call read_real_ctl_type(c_buf, hd_shell_ratio,                    &
     &                        spctl%ICB_to_CMB_ratio_ctl)
!
      call read_integer_ctl_type(c_buf, hd_num_radial_grp,              &
     &                           spctl%num_radial_layer_ctl)
      call read_integer_ctl_type(c_buf, hd_num_med_grp,                 &
     &                           spctl%num_med_layer_ctl)
!
      call read_control_array_i2(id_control, hd_list_radial_grp,        &
     &                           spctl%radial_layer_list_ctl, c_buf)
      call read_control_array_i2(id_control, hd_list_med_grp,           &
     &                           spctl%med_layer_list_ctl, c_buf)
!
      end subroutine read_control_shell_items
!
!   --------------------------------------------------------------------
!
      subroutine write_control_shell_define(id_control, spctl, level)
!
      use m_machine_parameter
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      type(sphere_data_control), intent(in) :: spctl
!
      integer(kind = kint), intent(inout) :: level
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(spctl%flag_shell_def .eqv. .FALSE.) return
!
      maxlen = len_trim(hd_sph_ctr_type)
      maxlen = max(maxlen, len_trim(hd_sph_g_type))
      maxlen = max(maxlen, len_trim(hd_r_grid_type))
!
      maxlen = max(maxlen, len_trim(hd_phi_symmetry))
      maxlen = max(maxlen, len_trim(hd_sph_truncate))
      maxlen = max(maxlen, len_trim(hd_ntheta_shell))
      maxlen = max(maxlen, len_trim(hd_nphi_shell))
!
      maxlen = max(maxlen, len_trim(hd_n_fluid_grid))
      maxlen = max(maxlen, len_trim(hd_cheby_increment))
!
      maxlen = max(maxlen, len_trim(hd_Min_radius))
      maxlen = max(maxlen, len_trim(hd_ICB_radius))
      maxlen = max(maxlen, len_trim(hd_CMB_radius))
      maxlen = max(maxlen, len_trim(hd_Max_radius))
!
      maxlen = max(maxlen, len_trim(hd_shell_size))
      maxlen = max(maxlen, len_trim(hd_shell_ratio))
!
      maxlen = max(maxlen, len_trim(hd_num_radial_grp))
      maxlen = max(maxlen, len_trim(hd_num_med_grp))
!
      level = write_begin_flag_for_ctl(id_control, level,               &
     &                                 spctl%block_name)
      call write_chara_ctl_type(id_control, level, maxlen,              &
     &                          spctl%sph_coef_type_ctl)
      call write_chara_ctl_type(id_control, level, maxlen,              &
     &                          spctl%sph_grid_type_ctl)
!
      call write_integer_ctl_type(id_control, level, maxlen,            &
     &                            spctl%ltr_ctl)
      call write_integer_ctl_type(id_control, level, maxlen,            &
     &                            spctl%phi_symmetry_ctl)
      call write_integer_ctl_type(id_control, level, maxlen,            &
     &                            spctl%ngrid_elevation_ctl)
      call write_integer_ctl_type(id_control, level, maxlen,            &
     &                            spctl%ngrid_azimuth_ctl)
!
      call write_chara_ctl_type(id_control, level, maxlen,              &
     &                          spctl%radial_grid_type_ctl)
      call write_integer_ctl_type(id_control, level, maxlen,            &
     &                          spctl%num_fluid_grid_ctl)
      call write_integer_ctl_type(id_control, level, maxlen,            &
     &                          spctl%increment_cheby_ctl)
!
      call write_real_ctl_type(id_control, level, maxlen,               &
     &                         spctl%fluid_core_size_ctl)
      call write_real_ctl_type(id_control, level, maxlen,               &
     &                         spctl%ICB_to_CMB_ratio_ctl)
      call write_real_ctl_type(id_control, level, maxlen,               &
     &                         spctl%Min_radius_ctl)
      call write_real_ctl_type(id_control, level, maxlen,               &
     &                         spctl%ICB_radius_ctl)
      call write_real_ctl_type(id_control, level, maxlen,               &
     &                         spctl%CMB_radius_ctl)
      call write_real_ctl_type(id_control, level, maxlen,               &
     &                         spctl%Max_radius_ctl)
!
      call write_control_array_i_r(id_control, level,                   &
     &                             spctl%radius_ctl)
      call write_control_array_r1(id_control, level,                    &
     &                            spctl%add_ext_layer_ctl)
!
      call write_control_array_c_i(id_control, level,                   &
     &                             spctl%radial_grp_ctl)
!
      call write_integer_ctl_type(id_control, level, maxlen,            &
     &                            spctl%num_radial_layer_ctl)
      call write_integer_ctl_type(id_control, level, maxlen,            &
     &                            spctl%num_med_layer_ctl)
!
      call write_control_array_i2(id_control, level,                    &
     &                            spctl%radial_layer_list_ctl)
      call write_control_array_i2(id_control, level,                    &
     &                            spctl%med_layer_list_ctl)
      level =  write_end_flag_for_ctl(id_control, level,                &
     &                                spctl%block_name)
!
      end subroutine write_control_shell_define
!
!   --------------------------------------------------------------------
!
      subroutine init_ctl_shell_define_label(hd_block, spctl)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(sphere_data_control), intent(inout) :: spctl
!
!
      spctl%block_name = hd_block
!
      call init_i_r_array_label(hd_numlayer_shell, spctl%radius_ctl)
      call init_c_i_array_label(hd_bc_sph, spctl%radial_grp_ctl)
      call init_real_ctl_array_label(hd_add_external_layer,             &
     &                               spctl%add_ext_layer_ctl)
!
!
      call init_chara_ctl_item_label(hd_sph_ctr_type,                   &
     &                               spctl%sph_coef_type_ctl)
      call init_chara_ctl_item_label(hd_sph_g_type,                     &
     &                               spctl%sph_grid_type_ctl)
      call init_chara_ctl_item_label(hd_r_grid_type,                    &
     &                               spctl%radial_grid_type_ctl)
!
      call init_int_ctl_item_label(hd_phi_symmetry,                     &
     &                             spctl%phi_symmetry_ctl)
      call init_int_ctl_item_label(hd_sph_truncate, spctl%ltr_ctl)
      call init_int_ctl_item_label(hd_ntheta_shell,                     &
     &                             spctl%ngrid_elevation_ctl)
      call init_int_ctl_item_label(hd_nphi_shell,                       &
     &                             spctl%ngrid_azimuth_ctl)
!
      call init_int_ctl_item_label(hd_n_fluid_grid,                     &
     &                             spctl%num_fluid_grid_ctl)
      call init_int_ctl_item_label(hd_cheby_increment,                  &
     &                             spctl%increment_cheby_ctl)
!
!
      call init_real_ctl_item_label(hd_Min_radius,                      &
     &                              spctl%Min_radius_ctl)
      call init_real_ctl_item_label(hd_ICB_radius,                      &
     &                              spctl%ICB_radius_ctl)
      call init_real_ctl_item_label(hd_CMB_radius,                      &
     &                              spctl%CMB_radius_ctl)
      call init_real_ctl_item_label(hd_Max_radius,                      &
     &                              spctl%Max_radius_ctl)
!
      call init_real_ctl_item_label(hd_shell_size,                      &
     &                              spctl%fluid_core_size_ctl)
      call init_real_ctl_item_label(hd_shell_ratio,                     &
     &                              spctl%ICB_to_CMB_ratio_ctl)
!
      call init_int_ctl_item_label(hd_num_radial_grp,                   &
     &                             spctl%num_radial_layer_ctl)
      call init_int_ctl_item_label(hd_num_med_grp,                      &
     &                             spctl%num_med_layer_ctl)
!
      call init_int2_ctl_array_label(hd_list_radial_grp,                &
     &                               spctl%radial_layer_list_ctl)
      call init_int2_ctl_array_label(hd_list_med_grp,                   &
     &                               spctl%med_layer_list_ctl)
!
      end subroutine init_ctl_shell_define_label
!
!   --------------------------------------------------------------------
!
      end module ctl_data_sphere_model_IO
