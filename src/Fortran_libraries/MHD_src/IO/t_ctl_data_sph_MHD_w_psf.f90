   !>@file   t_ctl_data_sph_MHD_w_psf.f90
!!@brief  module t_ctl_data_sph_MHD_w_psf
!!
!!@author H. Matsui
!>@brief   Control read routine
!!@date   programmed by H.Matsui and H.Okuda
!!@n                                    on July 2000 (ver 1.1)
!!@n        Modified by H. Matsui on July, 2006
!!@n        Modified by H. Matsui on May, 2007
!!@n        Modified by H. Matsui on Oct., 2007
!!@n        Modified by H. Matsui on Oct., 2012
!!
!!@verbatim
!!      subroutine read_control_4_sph_MHD_w_psf(MHD_ctl, add_SMHD_ctl,  &
!!     &                                        c_buf)
!!        type(mhd_simulation_control), intent(inout) :: MHD_ctl
!!        type(add_psf_sph_mhd_ctl), intent(inout) :: add_SMHD_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_control_4_sph_MHD_w_psf(MHD_ctl, add_SMHD_ctl, &
!!     &                                         c_buf)
!!      subroutine write_sph_mhd_ctl_w_psf(MHD_ctl,                     &
!!     &                                  add_SMHD_ctl, c_buf)
!!        character(len=kchara), intent(in) :: file_name
!!        type(mhd_simulation_control), intent(in) :: MHD_ctl
!!        type(add_psf_sph_mhd_ctl), intent(in) :: add_SMHD_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine dealloc_sph_mhd_ctl_w_psf(add_SMHD_ctl)
!!        type(add_psf_sph_mhd_ctl), intent(inout) :: add_SMHD_ctl
!!@endverbatim
!
      module t_ctl_data_sph_MHD_w_psf
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_MHD
      use t_ctl_data_MHD_model
      use t_ctl_data_SPH_MHD_control
      use t_ctl_data_4_sph_monitor
      use t_ctl_data_node_monitor
      use t_ctl_data_gen_sph_shell
!
      use t_control_data_surfacings
      use t_control_data_dynamo_sects
!
      implicit none
!
!
!>      Additional structures for spherical MHD dynamo with viz module
      type add_psf_sph_mhd_ctl
!>        Structures of visualization controls
        type(surfacing_controls) :: surfacing_ctls
!>        Structures of zonal mean controls
        type(sph_dynamo_section_controls) :: zm_sects
      end type add_psf_sph_mhd_ctl
!
!
      character(len=kchara), parameter, private                         &
     &                                 :: hd_mhd_ctl = 'MHD_control'
!
!   2nd level for MHD
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_org_data = 'org_data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_new_data = 'new_data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_shell = 'spherical_shell_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_model =   'model'
      character(len=kchara), parameter, private                         &
     &                    :: hd_control = 'control'
      character(len=kchara), parameter, private                         &
     &                    :: hd_pick_sph = 'sph_monitor_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_monitor_data = 'monitor_data_ctl'
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_viz_ctl = 'visual_control'
      character(len=kchara), parameter, private                         &
     &                    :: hd_dynamo_viz_ctl = 'dynamo_vizs_control'
!
!>      Here is the old label
      character(len=kchara), parameter, private                         &
     &                    :: hd_zm_viz_ctl = 'zonal_mean_control'
!
      private :: read_sph_mhd_ctl_w_psf, init_sph_mhd_ctl_w_psf_label
      private :: read_sph_mhd_ctl_w_psf_items
!
! ----------------------------------------------------------------------
!
      contains
!
! ----------------------------------------------------------------------
!
      subroutine read_control_4_sph_MHD_w_psf(MHD_ctl, add_SMHD_ctl,    &
     &                                        c_buf)
!
      type(mhd_simulation_control), intent(inout) :: MHD_ctl
      type(add_psf_sph_mhd_ctl), intent(inout) :: add_SMHD_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      c_buf%level = c_buf%level + 1
      call init_sph_mhd_ctl_w_psf_label(hd_mhd_ctl,                     &
     &                                  MHD_ctl, add_SMHD_ctl)
      open(c_buf%id_file, file = c_buf%file_name, status='old' )
!
      do
        call load_one_line_from_control(c_buf%id_file,                  &
     &                                  hd_mhd_ctl, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_sph_mhd_ctl_w_psf(hd_mhd_ctl,                         &
     &                              MHD_ctl, add_SMHD_ctl, c_buf)
        if(c_buf%error_file) return
        if(MHD_ctl%flag_sph_mhd_ctl) exit
      end do
      close(c_buf%id_file)
!
      c_buf%level = c_buf%level - 1
      if(c_buf%iend .gt. 0) return
!
      call section_step_ctls_to_time_ctl(add_SMHD_ctl%surfacing_ctls,   &
     &                                   MHD_ctl%smctl_ctl%tctl)
      call add_fields_4_scts_to_fld_ctl(add_SMHD_ctl%surfacing_ctls,    &
     &    MHD_ctl%model_ctl%fld_ctl%field_ctl)
!
      end subroutine read_control_4_sph_MHD_w_psf
!
! ----------------------------------------------------------------------
!
      subroutine write_control_4_sph_MHD_w_psf(MHD_ctl, add_SMHD_ctl,   &
     &                                         c_buf)
!
      use delete_data_files
!
      type(mhd_simulation_control), intent(in) :: MHD_ctl
      type(add_psf_sph_mhd_ctl), intent(in) :: add_SMHD_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_file_exist(c_buf%file_name)) then
        write(*,*) 'File ', trim(c_buf%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      write(*,*) 'Write MHD control file: ', trim(c_buf%file_name)
      open(c_buf%id_file, file = c_buf%file_name)
      call write_sph_mhd_ctl_w_psf(MHD_ctl, add_SMHD_ctl, c_buf)
      close(c_buf%id_file)
!
      end subroutine write_control_4_sph_MHD_w_psf
!
! ----------------------------------------------------------------------
! ----------------------------------------------------------------------
!
      subroutine read_sph_mhd_ctl_w_psf(hd_block, MHD_ctl,              &
     &                                  add_SMHD_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
      use ctl_data_MHD_model_IO
      use control_data_surfacing_IO
      use ctl_data_gen_sph_IO_wrap
!
      character(len=kchara), intent(in) :: hd_block
!
      type(mhd_simulation_control), intent(inout) :: MHD_ctl
      type(add_psf_sph_mhd_ctl), intent(inout) :: add_SMHD_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(MHD_ctl%flag_sph_mhd_ctl) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_sph_mhd_ctl_w_psf_items(MHD_ctl, add_SMHD_ctl, c_buf)
        if(c_buf%error_file) return
      end do
      MHD_ctl%flag_sph_mhd_ctl = .TRUE.
!
      end subroutine read_sph_mhd_ctl_w_psf
!
!   --------------------------------------------------------------------
!
      subroutine read_sph_mhd_ctl_w_psf_items(MHD_ctl, add_SMHD_ctl,    &
     &                                        c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
      use ctl_data_MHD_model_IO
      use control_data_surfacing_IO
      use ctl_data_gen_sph_IO_wrap
!
      type(mhd_simulation_control), intent(inout) :: MHD_ctl
      type(add_psf_sph_mhd_ctl), intent(inout) :: add_SMHD_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_platforms(c_buf%id_file, hd_platform,           &
     &                            MHD_ctl%plt, c_buf)
      call read_control_platforms(c_buf%id_file, hd_org_data,           &
     &                            MHD_ctl%org_plt, c_buf)
!
      call sel_read_ctl_block_sph_grids(hd_sph_shell,                   &
     &                                  MHD_ctl%fname_psph,             &
     &                                  MHD_ctl%psph_ctl, c_buf)
      if(c_buf%error_file) return
!
      call read_sph_mhd_model(c_buf%id_file, hd_model,                  &
     &                        MHD_ctl%model_ctl, c_buf)
      call read_sph_mhd_control(c_buf%id_file, hd_control,              &
     &                          MHD_ctl%smctl_ctl, c_buf)
!
      call read_monitor_data_ctl(c_buf%id_file, hd_monitor_data,        &
     &                           MHD_ctl%nmtr_ctl, c_buf)
      call read_sph_monitoring_ctl(c_buf%id_file, hd_pick_sph,          &
     &                             MHD_ctl%smonitor_ctl, c_buf)
!
      call s_read_surfacing_controls                                    &
     &   (hd_viz_ctl, add_SMHD_ctl%surfacing_ctls, c_buf)
      if(c_buf%error_file) return
!
      call read_dynamo_sects_control(hd_dynamo_viz_ctl,                 &
     &                               add_SMHD_ctl%zm_sects, c_buf)
      if(c_buf%error_file) return
!
      call read_dynamo_sects_control(hd_zm_viz_ctl,                     &
     &                               add_SMHD_ctl%zm_sects, c_buf)
!
      end subroutine read_sph_mhd_ctl_w_psf_items
!
!   --------------------------------------------------------------------
!
      subroutine write_sph_mhd_ctl_w_psf(MHD_ctl,                       &
     &                                  add_SMHD_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
      use ctl_data_MHD_model_IO
      use control_data_surfacing_IO
      use ctl_data_gen_sph_IO_wrap
!
      use write_control_elements
!
      type(mhd_simulation_control), intent(in) :: MHD_ctl
      type(add_psf_sph_mhd_ctl), intent(in) :: add_SMHD_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(MHD_ctl%flag_sph_mhd_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       MHD_ctl%block_name)
      call write_control_platforms(c_buf%id_file, hd_platform,          &
     &                             MHD_ctl%plt, c_buf%level)
      call write_control_platforms(c_buf%id_file, hd_org_data,          &
     &                             MHD_ctl%org_plt, c_buf%level)
!
      call sel_write_ctl_block_sph_grids(hd_sph_shell,                  &
     &                                   MHD_ctl%fname_psph,            &
     &                                   MHD_ctl%psph_ctl, c_buf)
!
      call write_sph_mhd_model(c_buf%id_file, MHD_ctl%model_ctl,        &
     &                         c_buf%level)
      call write_sph_mhd_control(c_buf%id_file, MHD_ctl%smctl_ctl,      &
     &                           c_buf%level)
!
      call write_monitor_data_ctl(c_buf%id_file, MHD_ctl%nmtr_ctl,      &
     &                            c_buf%level)
      call write_sph_monitoring_ctl(c_buf%id_file,                      &
     &                              MHD_ctl%smonitor_ctl, c_buf%level)
!
      call write_surfacing_controls(add_SMHD_ctl%surfacing_ctls, c_buf)
!
      call write_dynamo_sects_control(hd_dynamo_viz_ctl,                &
     &                                add_SMHD_ctl%zm_sects, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      MHD_ctl%block_name)
!
      end subroutine write_sph_mhd_ctl_w_psf
!
!   --------------------------------------------------------------------
!
      subroutine init_sph_mhd_ctl_w_psf_label(hd_block,                 &
     &                                        MHD_ctl, add_SMHD_ctl)
!
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
      use ctl_data_MHD_model_IO
      use control_data_surfacing_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(mhd_simulation_control), intent(inout) :: MHD_ctl
      type(add_psf_sph_mhd_ctl), intent(inout) :: add_SMHD_ctl
!
!
      MHD_ctl%block_name = trim(hd_block)
      call init_platforms_labels(hd_platform, MHD_ctl%plt)
      call init_platforms_labels(hd_org_data, MHD_ctl%org_plt)
      call init_parallel_shell_ctl_label(hd_sph_shell,                  &
     &                                   MHD_ctl%psph_ctl)
      call init_sph_mhd_model_label(hd_model, MHD_ctl%model_ctl)
      call init_sph_mhd_control_label(hd_control, MHD_ctl%smctl_ctl)
      call init_sph_monitoring_labels(hd_pick_sph,                      &
     &                                MHD_ctl%smonitor_ctl)
      call init_surfacing_ctl_label(hd_viz_ctl,                         &
     &                              add_SMHD_ctl%surfacing_ctls)
      call init_dynamo_sects_ctl_label(hd_dynamo_viz_ctl,               &
     &                                 add_SMHD_ctl%zm_sects)
      call init_monitor_data_ctl_label(hd_monitor_data,                 &
     &                                 MHD_ctl%nmtr_ctl)
!
      end subroutine init_sph_mhd_ctl_w_psf_label
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine dealloc_sph_mhd_ctl_w_psf(add_SMHD_ctl)
!
      type(add_psf_sph_mhd_ctl), intent(inout) :: add_SMHD_ctl
!
!
      call dealloc_surfacing_controls(add_SMHD_ctl%surfacing_ctls)
      call dealloc_dynamo_sects_control(add_SMHD_ctl%zm_sects)
!
      end subroutine dealloc_sph_mhd_ctl_w_psf
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_sph_MHD_w_psf
