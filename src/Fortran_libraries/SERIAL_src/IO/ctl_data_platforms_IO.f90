!>@file   ctl_data_platforms_IO.f90
!!        module ctl_data_platforms_IO
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!> @brief Control input routine for data file headers
!!
!!@verbatim
!!      integer(kind = kint)                                            &
!!     &               function max_label_len_paltform_ctl(length_base)
!!        integer(kind = kint), intent(in) :: length_base
!!        integer(kind = kint) :: maxlen
!!      subroutine init_platforms_labels(hd_block, plt)
!!      subroutine read_platform_ctl_items(plt, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(platform_data_control), intent(inout) :: plt
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_platform_ctl_items(maxlen, plt, c_buf)
!!        integer(kind = kint), intent(in) :: maxlen
!!        type(platform_data_control), intent(in) :: plt
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! ------------------------------------------------------------------
!!      Example of control parameters
!!
!!    begin data_files_def
!!      debug_flag_ctl            'ON'
!!
!!      num_subdomain_ctl           2
!!      num_smp_ctl                 4
!!
!!      mesh_file_prefix            'mesh/in'
!!
!!      sph_file_prefix             'sph_shell/in'
!!
!!      coriolis_int_file_name      'sph_shell/rot_int.dat'
!!      boundary_data_file_name     'bc_spec.dat'
!!      radial_field_file_name      'radial_data.dat'
!!
!!      interpolate_sph_to_fem_ctl  'sph_shell/sph_to_fem'
!!      interpolate_fem_to_sph_ctl  'sph_shell/fem_to_sph'
!!
!!      field_file_prefix           'field/out'
!!      restart_file_prefix         'restart/rst'
!!
!!      spectr_field_file_prefix    'sph_spectr/spectr'
!!
!!      rayleigh_spectr_dir            'Checkpoints/'
!!      rayleigh_field_dir             'Spherical_3D/'
!!
!!      mesh_file_fmt_ctl           'ascii'
!!      restart_file_fmt_ctl        'ascii'
!!      field_file_fmt_ctl          'ucd_ascii'
!!      sph_file_fmt_ctl            'ascii'
!!      spectr_field_fmt_ctl        'ascii'
!!      itp_file_fmt_ctl            'ascii'
!!      coriolis_file_fmt_ctl       'ascii'
!!
!!      delete_original_data_flag       'YES'
!!    end data_files_def
!! ------------------------------------------------------------------
!!@endverbatim
!!
      module ctl_data_platforms_IO
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_control_array_character
      use t_control_array_integer
      use t_ctl_data_4_platforms
!
      implicit  none
!
!   file and domain controls
!
      character(len=kchara), parameter, private                         &
     &       :: hd_num_subdomain = 'num_subdomain_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_num_smp =       'num_smp_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_mesh_header =   'mesh_file_prefix'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_udt_header =    'field_file_prefix'
      character(len=kchara), parameter, private                         &
     &       :: hd_rst_header =    'restart_file_prefix'
      character(len=kchara), parameter, private                         &
     &       :: hd_spectr_header = 'spectr_field_file_prefix'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_sph_files_header =    'sph_file_prefix'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_rayleigh_spectr_dir = 'rayleigh_spectr_dir'
      character(len=kchara), parameter, private                         &
     &       :: hd_rayleigh_field_dir =  'rayleigh_field_dir'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_coriolis_tri_int_name = 'coriolis_int_file_name'
      character(len=kchara), parameter, private                         &
     &       :: hd_bc_data_file_name =     'boundary_data_file_name'
      character(len=kchara), parameter, private                         &
     &       :: hd_radial_data_file_name = 'radial_field_file_name'
      character(len=kchara), parameter, private                         &
     &       :: hd_itp_sph_to_fem =        'interpolate_sph_to_fem_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_itp_fem_to_sph =        'interpolate_fem_to_sph_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_mesh_file_fmt =      'mesh_file_fmt_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_rst_files_fmt =      'restart_file_fmt_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_udt_files_fmt =      'field_file_fmt_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_sph_files_fmt =      'sph_file_fmt_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_itp_files_fmt =      'itp_file_fmt_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_spect_field_fmt =    'spectr_field_fmt_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_coriolis_file_fmt =  'coriolis_file_fmt_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_debug_flag_ctl =     'debug_flag_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_del_org_data =       'delete_original_data_flag'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_platform_ctl_items(plt, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
!
      type(platform_data_control), intent(inout) :: plt
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
        call read_integer_ctl_type                                      &
     &     (c_buf, hd_num_subdomain, plt%ndomain_ctl)
        call read_integer_ctl_type(c_buf, hd_num_smp, plt%num_smp_ctl)
!
!
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_mesh_header, plt%mesh_file_prefix)
!
        call read_chara_ctl_type(c_buf, hd_udt_header,                  &
     &      plt%field_file_prefix)
        call read_chara_ctl_type(c_buf, hd_rst_header,                  &
     &      plt%restart_file_prefix)
        call read_chara_ctl_type(c_buf, hd_spectr_header,               &
     &      plt%spectr_field_file_prefix)
!
        call read_chara_ctl_type(c_buf, hd_sph_files_header,            &
     &       plt%sph_file_prefix)
!
        call read_chara_ctl_type(c_buf, hd_coriolis_tri_int_name,       &
     &      plt%coriolis_int_file_name)
        call read_chara_ctl_type(c_buf, hd_bc_data_file_name,           &
     &      plt%bc_data_file_name_ctl)
        call read_chara_ctl_type(c_buf, hd_radial_data_file_name,       &
     &      plt%radial_data_file_name_ctl)
!
        call read_chara_ctl_type(c_buf, hd_itp_sph_to_fem,              &
     &      plt%interpolate_sph_to_fem)
        call read_chara_ctl_type(c_buf, hd_itp_fem_to_sph,              &
     &      plt%interpolate_fem_to_sph)
!
        call read_chara_ctl_type(c_buf, hd_rayleigh_spectr_dir,         &
     &       plt%rayleigh_spectr_dir)
        call read_chara_ctl_type(c_buf, hd_rayleigh_field_dir,          &
     &       plt%rayleigh_field_dir)
!
        call read_chara_ctl_type(c_buf, hd_mesh_file_fmt,               &
     &      plt%mesh_file_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_rst_files_fmt,               &
     &      plt%restart_file_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_udt_files_fmt,               &
     &      plt%field_file_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_sph_files_fmt,               &
     &      plt%sph_file_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_itp_files_fmt,               &
     &      plt%itp_file_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_spect_field_fmt,             &
     &      plt%spectr_field_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_coriolis_file_fmt,           &
     &      plt%coriolis_file_fmt_ctl)
!
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_debug_flag_ctl, plt%debug_flag_ctl)
!
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_del_org_data, plt%del_org_data_ctl)
!
      end subroutine read_platform_ctl_items
!
!  ---------------------------------------------------------------------
!
      subroutine write_platform_ctl_items(maxlen, plt, c_buf)
!
      use t_read_control_elements
      use write_control_elements
!
      integer(kind = kint), intent(in) :: maxlen
      type(platform_data_control), intent(in) :: plt
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%debug_flag_ctl)
!
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            plt%ndomain_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            plt%num_smp_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%mesh_file_prefix)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%sph_file_prefix)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%restart_file_prefix)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%field_file_prefix)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%spectr_field_file_prefix)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%mesh_file_fmt_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%sph_file_fmt_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%restart_file_fmt_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%field_file_fmt_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%spectr_field_fmt_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%bc_data_file_name_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%radial_data_file_name_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%rayleigh_spectr_dir)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%rayleigh_field_dir)
!
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%coriolis_int_file_name)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%interpolate_sph_to_fem)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%interpolate_fem_to_sph)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%coriolis_file_fmt_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%itp_file_fmt_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          plt%del_org_data_ctl)
!
      end subroutine write_platform_ctl_items
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine init_platforms_labels(hd_block, plt)
!
      character(len=kchara), intent(in) :: hd_block
      type(platform_data_control), intent(inout) :: plt
!
!
      plt%block_name = trim(hd_block)
      call init_int_ctl_item_label(hd_num_subdomain, plt%ndomain_ctl)
      call init_int_ctl_item_label(hd_num_smp, plt%num_smp_ctl)
!
!
      call init_chara_ctl_item_label(hd_mesh_header,                    &
     &                               plt%mesh_file_prefix)
!
      call init_chara_ctl_item_label(hd_udt_header,                     &
     &                               plt%field_file_prefix)
      call init_chara_ctl_item_label(hd_rst_header,                     &
     &                               plt%restart_file_prefix)
      call init_chara_ctl_item_label(hd_spectr_header,                  &
     &                               plt%spectr_field_file_prefix)
!
      call init_chara_ctl_item_label(hd_sph_files_header,               &
     &                               plt%sph_file_prefix)
!
      call init_chara_ctl_item_label(hd_coriolis_tri_int_name,          &
     &                               plt%coriolis_int_file_name)
      call init_chara_ctl_item_label(hd_bc_data_file_name,              &
     &                               plt%bc_data_file_name_ctl)
      call init_chara_ctl_item_label(hd_radial_data_file_name,          &
     &                               plt%radial_data_file_name_ctl)
!
      call init_chara_ctl_item_label(hd_itp_sph_to_fem,                 &
     &                               plt%interpolate_sph_to_fem)
      call init_chara_ctl_item_label(hd_itp_fem_to_sph,                 &
     &                               plt%interpolate_fem_to_sph)
!
      call init_chara_ctl_item_label(hd_rayleigh_spectr_dir,            &
     &                               plt%rayleigh_spectr_dir)
      call init_chara_ctl_item_label(hd_rayleigh_field_dir,             &
     &                               plt%rayleigh_field_dir)
!
      call init_chara_ctl_item_label(hd_mesh_file_fmt,                  &
     &                               plt%mesh_file_fmt_ctl)
      call init_chara_ctl_item_label(hd_rst_files_fmt,                  &
     &                               plt%restart_file_fmt_ctl)
      call init_chara_ctl_item_label(hd_udt_files_fmt,                  &
     &                               plt%field_file_fmt_ctl)
      call init_chara_ctl_item_label(hd_sph_files_fmt,                  &
     &                               plt%sph_file_fmt_ctl)
      call init_chara_ctl_item_label(hd_itp_files_fmt,                  &
     &                               plt%itp_file_fmt_ctl)
      call init_chara_ctl_item_label(hd_spect_field_fmt,                &
     &                               plt%spectr_field_fmt_ctl)
      call init_chara_ctl_item_label(hd_coriolis_file_fmt,              &
     &                               plt%coriolis_file_fmt_ctl)
!
      call init_chara_ctl_item_label(hd_debug_flag_ctl,                 &
                                     plt%debug_flag_ctl)
!
      call init_chara_ctl_item_label(hd_del_org_data,                   &
     &                               plt%del_org_data_ctl)
!
      end subroutine init_platforms_labels
!
!   --------------------------------------------------------------------
!
      integer(kind = kint)                                              &
     &               function max_label_len_paltform_ctl(length_base)
!
      integer(kind = kint), intent(in) :: length_base
      integer(kind = kint) :: maxlen
!
      maxlen = length_base
      maxlen = len_trim(hd_debug_flag_ctl)
      maxlen = max(maxlen, len_trim(hd_num_subdomain))
      maxlen = max(maxlen, len_trim(hd_num_smp))
      maxlen = max(maxlen, len_trim(hd_mesh_header))
      maxlen = max(maxlen, len_trim(hd_udt_header))
      maxlen = max(maxlen, len_trim(hd_rst_header))
      maxlen = max(maxlen, len_trim(hd_spectr_header))
      maxlen = max(maxlen, len_trim(hd_sph_files_header))
      maxlen = max(maxlen, len_trim(hd_coriolis_tri_int_name))
      maxlen = max(maxlen, len_trim(hd_bc_data_file_name))
      maxlen = max(maxlen, len_trim(hd_radial_data_file_name))
      maxlen = max(maxlen, len_trim(hd_itp_sph_to_fem))
      maxlen = max(maxlen, len_trim(hd_mesh_file_fmt))
      maxlen = max(maxlen, len_trim(hd_rst_files_fmt))
      maxlen = max(maxlen, len_trim(hd_udt_files_fmt))
      maxlen = max(maxlen, len_trim(hd_sph_files_fmt))
      maxlen = max(maxlen, len_trim(hd_itp_files_fmt))
      maxlen = max(maxlen, len_trim(hd_spect_field_fmt))
      maxlen = max(maxlen, len_trim(hd_itp_fem_to_sph))
      maxlen = max(maxlen, len_trim(hd_coriolis_file_fmt))
      maxlen = max(maxlen, len_trim(hd_del_org_data))
!
      max_label_len_paltform_ctl = maxlen
!
      end function max_label_len_paltform_ctl
!
!   --------------------------------------------------------------------
!
      end module  ctl_data_platforms_IO
