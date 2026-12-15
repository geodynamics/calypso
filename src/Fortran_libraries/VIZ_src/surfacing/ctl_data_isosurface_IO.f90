!>@file   ctl_data_isosurface_IO.f90
!!@brief  module ctl_data_isosurface_IO
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for each isosurface
!!
!!@verbatim
!!      subroutine init_iso_ctl_stract(hd_block, iso_c)
!!      subroutine s_read_iso_control_data(id_control, hd_block,        &
!!     &                                   iso_c, c_buf)
!!      subroutine read_iso_control_items(id_control, iso_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        type(iso_ctl), intent(inout) :: iso_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_iso_control_data(id_control, iso_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        type(iso_ctl), intent(in) :: iso_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!     example of control for Kemo's surface rendering
!!
!!  begin isosurface_ctl
!!    isosurface_file_prefix    'psf'
!!    isosurface_file_format     ucd
!!
!!    begin isosurf_define
!!      isosurf_field        pressure
!!      isosurf_component      scalar
!!      isosurf_value            4000.0
!!
!!      array isosurf_area_ctl   2
!!        isosurf_area_ctl   inner_core   end
!!        isosurf_area_ctl   outer_core   end
!!      end array isosurf_area_ctl
!!    end isosurf_define
!!
!!    begin field_on_isosurf
!!      result_type      constant
!!      result_value     0.7
!!      array output_field   2
!!        output_field    velocity         vector   end
!!        output_field    magnetic_field   radial   end
!!      end array output_field
!!    end field_on_isosurf
!!  end isosurface_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!!    isosurface_file_format:
!!           'VTK', 'VTK_gz', 'ISO', 'ISO_gz',
!!           'UCD', 'UCD_gz', 'binary', 'binary_gz',
!!
!!    result_type:  (Original name: display_method)
!!                   specified_fields
!!                   constant
!!    num_result_comp: number of fields
!!    output_field: (Original name: color_comp and color_subcomp)
!!         field and componenet name for output
!!           x, y, z, radial, elevation, azimuth, cylinder_r
!!           norm, vector, tensor, spherical_vector, cylindrical_vector
!!    result_value: (Original name: specified_color)
!!
!!    
!!
!!    isosurf_data: field for isosurface
!!    isosurf_comp: component for isosurface
!!           x, y, z, radial, elevation, azimuth, cylinder_r, norm
!!    isosurf_value:  value for isosurface
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module ctl_data_isosurface_IO
!
      use m_precision
!
      use m_constants
      use m_machine_parameter
      use t_control_data_4_iso
      use t_read_control_elements
      use t_control_array_character
      use t_control_data_4_iso_def
      use t_control_data_4_fld_on_psf
!
      implicit  none
!
!     2nd level for isosurface_ctl
      character(len=kchara), parameter, private                         &
     &             :: hd_isosurf_prefix = 'isosurface_file_prefix'
      character(len=kchara), parameter, private                         &
     &             :: hd_isosurf_format = 'isosurface_file_format'
      character(len=kchara), parameter, private                         &
     &             :: hd_iso_define =     'isosurf_define'
      character(len=kchara), parameter, private                         &
     &             :: hd_field_on_iso =   'field_on_isosurf'
!
!      Deprecated labels
!
      character(len=kchara), parameter, private                         &
     &             :: hd_iso_file_head = 'iso_file_head'
      character(len=kchara), parameter, private                         &
     &             :: hd_iso_out_type =   'iso_output_type'
      character(len=kchara), parameter, private                         &
     &             :: hd_iso_result = 'isosurf_result_define'
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine s_read_iso_control_data(id_control, hd_block,          &
     &                                   iso_c, c_buf)
!
      use skip_comment_f
      use ctl_data_fld_on_psf_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(iso_ctl), intent(inout) :: iso_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(iso_c%flag_iso_ctl) return
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_iso_control_items(id_control, iso_c, c_buf)
      end do
      iso_c%flag_iso_ctl = .TRUE.
!
      end subroutine s_read_iso_control_data
!
!   --------------------------------------------------------------------
!
      subroutine read_iso_control_items(id_control, iso_c, c_buf)
!
      use skip_comment_f
      use ctl_data_fld_on_psf_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      type(iso_ctl), intent(inout) :: iso_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_ctl_block_fld_on_psf(id_control, hd_field_on_iso, &
     &                                   iso_c%fname_fld_on_iso,      &
     &                                   iso_c%fld_on_iso_c, c_buf)
      if(c_buf%error_file) return
!
      call sel_read_ctl_block_fld_on_psf(id_control, hd_iso_result,   &
     &                                   iso_c%fname_fld_on_iso,      &
     &                                   iso_c%fld_on_iso_c, c_buf)
      if(c_buf%error_file) return
!
      call read_iso_define_data(id_control, hd_iso_define,            &
     &                          iso_c%iso_def_c, c_buf)
!
      call read_chara_ctl_type(c_buf, hd_isosurf_prefix,              &
     &                         iso_c%iso_file_head_ctl)
      call read_chara_ctl_type(c_buf, hd_isosurf_format,              &
     &                         iso_c%iso_file_format_ctl)
!
      call read_chara_ctl_type(c_buf, hd_iso_file_head,               &
     &                         iso_c%iso_file_head_ctl)
      call read_chara_ctl_type(c_buf, hd_iso_out_type,                &
     &                         iso_c%iso_file_format_ctl)
!
      end subroutine read_iso_control_items
!
!   --------------------------------------------------------------------
!
      subroutine write_iso_control_data(id_control, iso_c, c_buf)
!
      use write_control_elements
      use ctl_data_fld_on_psf_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      type(iso_ctl), intent(in) :: iso_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(iso_c%flag_iso_ctl .eqv. .FALSE.) return
!
      maxlen = len_trim(hd_isosurf_prefix)
      maxlen = max(maxlen, len_trim(hd_isosurf_format))
!
      c_buf%level = write_begin_flag_for_ctl(id_control, c_buf%level,   &
     &                                       iso_c%block_name)
!
      call write_chara_ctl_type(id_control, c_buf%level, maxlen,        &
     &                          iso_c%iso_file_head_ctl)
      call write_chara_ctl_type(id_control, c_buf%level, maxlen,        &
     &                          iso_c%iso_file_format_ctl)
!
      call write_iso_define_data(id_control, hd_iso_define,             &
     &                           iso_c%iso_def_c, c_buf%level)
      call sel_write_ctl_block_fld_on_psf(id_control, hd_field_on_iso,  &
     &    iso_c%fname_fld_on_iso, iso_c%fld_on_iso_c, c_buf)
      c_buf%level =  write_end_flag_for_ctl(id_control, c_buf%level,    &
     &                                      iso_c%block_name)
!
      end subroutine write_iso_control_data
!
!   --------------------------------------------------------------------
!
      subroutine init_iso_ctl_stract(hd_block, iso_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(iso_ctl), intent(inout) :: iso_c
!
!
      iso_c%block_name = hd_block
      call init_iso_define_control(hd_iso_define, iso_c%iso_def_c)
      call init_fld_on_psf_control(hd_field_on_iso, iso_c%fld_on_iso_c)
!
      call init_chara_ctl_item_label(hd_isosurf_prefix,                 &
     &                               iso_c%iso_file_head_ctl)
      call init_chara_ctl_item_label(hd_iso_file_head,                  &
     &                               iso_c%iso_file_head_ctl)
      call init_chara_ctl_item_label(hd_isosurf_format,                 &
     &                               iso_c%iso_file_format_ctl)
!
      end subroutine init_iso_ctl_stract
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_isosurface_IO
