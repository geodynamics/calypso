!>@file   control_data_surfacing_IO.f90
!!@brief  module control_data_surfacing_IO
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for visualization controls
!!
!!@verbatim
!!      subroutine init_surfacing_ctl_label(hd_block, surfacing_ctls)
!!      subroutine s_read_surfacing_controls(hd_block,                   &
!!     &                                     surfacing_ctls, c_buf)
!!      subroutine read_surfacing_ctl_items(surfacing_ctls, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(surfacing_controls), intent(inout) :: surfacing_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_surfacing_controls(surfacing_ctls, c_buf)
!!        type(surfacing_controls), intent(in) :: surfacing_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  begin visual_control
!!    delta_t_sectioning_ctl   1.0e-3
!!    i_step_sectioning_ctl    400
!!    array  cross_section_ctl  1
!!      ....
!!    end array cross_section_ctl
!!
!!    delta_t_isosurface_ctl   1.0e-3
!!    i_step_isosurface_ctl    400
!!    array  isosurface_ctl  1
!!      ....
!!    end array isosurface_ctl
!!
!!    delta_t_field_ctl        1.0e-3
!!    i_step_field_ctl         800
!!    output_field_file_fmt_ctl   'VTK'
!!  end visual_control
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module control_data_surfacing_IO
!
      use m_precision
      use m_machine_parameter
!
      use t_control_data_surfacings
      use t_control_data_sections
      use t_control_data_isosurfaces
      use t_control_array_real
      use t_control_array_character
      use t_control_array_integer
!
      implicit  none
!
!     Top level
      character(len=kchara), parameter, private                         &
     &             :: hd_section_ctl = 'cross_section_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_isosurf_ctl = 'isosurface_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_i_step_section =   'i_step_sectioning_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_i_step_isosurf =   'i_step_isosurface_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_i_step_ucd =       'i_step_field_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_delta_t_section =   'delta_t_sectioning_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_delta_t_isosurf =   'delta_t_isosurface_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_delta_t_ucd =       'delta_t_field_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_output_fld_file_fmt = 'output_field_file_fmt_ctl'
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine s_read_surfacing_controls(hd_block,                    &
     &                                     surfacing_ctls, c_buf)
!
      use t_read_control_elements
      use ctl_array_sections_IO_wrap
      use ctl_array_isosurfs_IO_wrap
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(surfacing_controls), intent(inout) :: surfacing_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(surfacing_ctls%i_surfacing_control .gt. 0) return
      call init_psf_ctls_labels(hd_section_ctl,                         &
     &                          surfacing_ctls%psf_s_ctls)
      call init_iso_ctls_labels(hd_isosurf_ctl,                         &
     &                          surfacing_ctls%iso_s_ctls)
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_surfacing_ctl_items(surfacing_ctls, c_buf)
        if(c_buf%error_file) return
      end do
      surfacing_ctls%i_surfacing_control = 1
!
      end subroutine s_read_surfacing_controls
!
!   --------------------------------------------------------------------
!
      subroutine read_surfacing_ctl_items(surfacing_ctls, c_buf)
!
      use t_read_control_elements
      use ctl_array_sections_IO_wrap
      use ctl_array_isosurfs_IO_wrap
      use skip_comment_f
!
      type(surfacing_controls), intent(inout) :: surfacing_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_section_ctl_array                                   &
     &   (hd_section_ctl, surfacing_ctls%psf_s_ctls, c_buf)
      if(c_buf%error_file) return
      call sel_read_isosurfs_ctl_array                                  &
     &   (hd_isosurf_ctl, surfacing_ctls%iso_s_ctls, c_buf)
      if(c_buf%error_file) return
!
      call read_real_ctl_type(c_buf, hd_delta_t_section,                &
     &                        surfacing_ctls%delta_t_psf_s_ctl)
      call read_real_ctl_type(c_buf, hd_delta_t_isosurf,                &
     &                        surfacing_ctls%delta_t_iso_s_ctl)
      call read_real_ctl_type(c_buf, hd_delta_t_ucd,                    &
     &                        surfacing_ctls%delta_t_ucd_s_ctl)
!
      call read_integer_ctl_type(c_buf, hd_i_step_section,              &
     &                           surfacing_ctls%i_step_psf_s_ctl)
      call read_integer_ctl_type(c_buf, hd_i_step_isosurf,              &
     &                           surfacing_ctls%i_step_iso_s_ctl)
      call read_integer_ctl_type(c_buf, hd_i_step_ucd,                  &
     &                           surfacing_ctls%i_step_ucd_s_ctl)
!
      call read_chara_ctl_type(c_buf, hd_output_fld_file_fmt,           &
     &    surfacing_ctls%output_ucd_fmt_s_ctl)
!
      end subroutine read_surfacing_ctl_items
!
!   --------------------------------------------------------------------
!
      subroutine write_surfacing_controls(surfacing_ctls, c_buf)
!
      use t_read_control_elements
      use ctl_array_sections_IO_wrap
      use ctl_array_isosurfs_IO_wrap
      use write_control_elements
      use skip_comment_f
!
      type(surfacing_controls), intent(in) :: surfacing_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(surfacing_ctls%i_surfacing_control .le. 0) return
!
      maxlen = len_trim(hd_delta_t_section)
      maxlen = max(maxlen, len_trim(hd_i_step_section))
      maxlen = max(maxlen, len_trim(hd_delta_t_isosurf))
      maxlen = max(maxlen, len_trim(hd_i_step_isosurf))
      maxlen = max(maxlen, len_trim(hd_delta_t_ucd))
      maxlen = max(maxlen, len_trim(hd_i_step_ucd))
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       surfacing_ctls%block_name)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         surfacing_ctls%delta_t_psf_s_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            surfacing_ctls%i_step_psf_s_ctl)
      call sel_write_section_ctl_array                                  &
     &   (hd_section_ctl, surfacing_ctls%psf_s_ctls, c_buf)
!
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         surfacing_ctls%delta_t_iso_s_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                         surfacing_ctls%i_step_iso_s_ctl)
      call sel_write_isosurfs_ctl_array                                 &
     &   (hd_isosurf_ctl, surfacing_ctls%iso_s_ctls, c_buf)
!
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         surfacing_ctls%delta_t_ucd_s_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            surfacing_ctls%i_step_ucd_s_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          surfacing_ctls%output_ucd_fmt_s_ctl)
!
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      surfacing_ctls%block_name)
!
      end subroutine write_surfacing_controls
!
!   --------------------------------------------------------------------
!
      subroutine init_surfacing_ctl_label(hd_block, surfacing_ctls)
!
      character(len=kchara), intent(in) :: hd_block
      type(surfacing_controls), intent(inout) :: surfacing_ctls
!
!
      surfacing_ctls%block_name = hd_block
      call init_psf_ctls_labels(hd_section_ctl,                         &
     &                          surfacing_ctls%psf_s_ctls)
      call init_iso_ctls_labels(hd_isosurf_ctl,                         &
     &                          surfacing_ctls%iso_s_ctls)
!
        call init_real_ctl_item_label(hd_delta_t_section,               &
     &      surfacing_ctls%delta_t_psf_s_ctl)
        call init_real_ctl_item_label(hd_delta_t_isosurf,               &
     &      surfacing_ctls%delta_t_iso_s_ctl)
        call init_real_ctl_item_label(hd_delta_t_ucd,                   &
     &      surfacing_ctls%delta_t_ucd_s_ctl)
!
        call init_int_ctl_item_label(hd_i_step_section,                 &
     &      surfacing_ctls%i_step_psf_s_ctl)
        call init_int_ctl_item_label(hd_i_step_isosurf,                 &
     &      surfacing_ctls%i_step_iso_s_ctl)
        call init_int_ctl_item_label(hd_i_step_ucd,                     &
     &      surfacing_ctls%i_step_ucd_s_ctl)
!
        call init_chara_ctl_item_label(hd_output_fld_file_fmt,          &
     &      surfacing_ctls%output_ucd_fmt_s_ctl)
!
      end subroutine init_surfacing_ctl_label
!
!   --------------------------------------------------------------------
!
      end module control_data_surfacing_IO
