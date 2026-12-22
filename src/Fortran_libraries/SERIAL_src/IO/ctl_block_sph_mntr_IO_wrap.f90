!>@file   ctl_block_sph_mntr_IO_wrap.f90
!!        module ctl_block_sph_mntr_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in Dec. 2026
!!
!>@brief  control block IO selector for spherical shell sprctor monitor
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_sph_monitor(hd_block, file_name,  &
!!     &                                          smonitor_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!      type(sph_monitor_control), intent(inout), target                &
!!     &                                     :: smonitor_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_block_sph_monitor(hd_block, file_name, &
!!     &                                           smonitor_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!      type(sph_monitor_control), intent(in), target :: smonitor_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!
!!      control block for pickup spherical harmonics
!!
!!  begin sph_monitor_ctl
!!    volume_average_prefix        'sph_ave_volume'
!!    volume_pwr_spectr_prefix     'sph_pwr_volume'
!!    volume_work_spectr_prefix    'sph_work_convective'
!!    volume_pwr_spectr_format     'gzip'
!!
!!    degree_spectra_switch         'On'
!!    order_spectra_switch          'On'
!!    diff_lm_spectra_switch        'On'
!!    axisymmetric_power_switch     'On'
!!
!!    nusselt_number_prefix        'Nusselt'
!!    nusselt_number_format        'gzip'
!!
!!    heat_Nusselt_number_prefix        'Nusselt_temp'
!!    comp_Nusselt_number_prefix        'Nusselt_comp'
!!    heat_Nusselt_number_format        'gzip'
!!    comp_Nusselt_number_format        'gzip'
!!
!!    CMB_average_file_prefix         'CMB_average'
!!    CMB_average_file_format         'gzip'
!!
!!    typical_scale_prefix         'typical_scale'
!!    typical_scale_format         'gzip'
!!
!!    array volume_spectrum_ctl
!!      ...
!!    end array volume_spectrum_ctl
!!
!!    begin layered_spectrum_ctl
!!      ...
!!    end   layered_spectrum_ctl
!!
!!    begin gauss_coefficient_ctl
!!      ...
!!    end   gauss_coefficient_ctl
!!
!!    begin pickup_spectr_ctl
!!      ...
!!    end   pickup_spectr_ctl
!!
!!    array fields_on_circle_ctl
!!      ...
!!    array fields_on_circle_ctl
!!
!!    begin sph_dipolarity_ctl
!!      ...
!!    end sph_dipolarity_ctl
!!
!!    begin dynamo_benchmark_data_ctl
!!      ...
!!    end dynamo_benchmark_data_ctl
!!  end sph_monitor_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_block_sph_mntr_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_4_sph_monitor
!
      implicit  none
!
      private :: read_ctl_file_sph_monitor_c
      private :: read_ctl_data_sph_monitor_c
!
      private :: set_sph_monitor_flag_c
      private :: exit_sph_monitor_flag_c
      private :: read_sph_monitoring_ctl_item_c
      private :: write_sph_monitoring_ctl_c
      private :: init_sph_monitoring_labels_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_sph_monitor(hd_block, file_name,    &
     &                                          smonitor_ctl, c_buf)
!
      use select_control_block_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(sph_monitor_control), intent(inout), target                  &
     &                                     :: smonitor_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, hd_block, file_name,       &
     &                               c_loc(smonitor_ctl), c_buf,        &
     &                               read_ctl_file_sph_monitor_c,       &
     &                               read_ctl_data_sph_monitor_c)
!
      end subroutine sel_read_ctl_block_sph_monitor
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_sph_monitor(hd_block, file_name,   &
     &                                           smonitor_ctl, c_buf)
!
      use select_control_block_IO
!
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(sph_monitor_control), intent(in), target :: smonitor_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, hd_block, file_name,       &
    &                                c_loc(smonitor_ctl), c_buf,        &
    &                                write_sph_monitoring_ctl_c,        &
    &                                exit_sph_monitor_flag_c)
!
      end subroutine sel_write_ctl_block_sph_monitor
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_sph_monitor_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_sph_monitor_c,               &
     &                       init_sph_monitoring_labels_c,              &
     &                       exit_sph_monitor_flag_c)
!
      end subroutine read_ctl_file_sph_monitor_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_sph_monitor_c(hd_block, blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_block_loop(hd_block, blk_ptr, c_buf,            &
     &                             read_sph_monitoring_ctl_item_c,      &
     &                             set_sph_monitor_flag_c,              &
     &                             exit_sph_monitor_flag_c)
!
      end subroutine read_ctl_data_sph_monitor_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_sph_monitor_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(sph_monitor_control), pointer :: smonitor_ctl
!
      call c_f_pointer(blk_ptr, smonitor_ctl)
      smonitor_ctl%flag_sph_monitor = flag
!
      end subroutine set_sph_monitor_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_sph_monitor_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(sph_monitor_control), pointer :: smonitor_ctl
!
      call c_f_pointer(blk_ptr, smonitor_ctl)
      exit_sph_monitor_flag_c = smonitor_ctl%flag_sph_monitor
!
      end function exit_sph_monitor_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_sph_monitoring_ctl_item_c(blk_ptr, c_buf)
!
      use ctl_data_sph_monitor_IO
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(sph_monitor_control), pointer :: smonitor_ctl
!
      call c_f_pointer(blk_ptr, smonitor_ctl)
      call read_sph_monitoring_ctl_item(smonitor_ctl, c_buf)
!
      end subroutine read_sph_monitoring_ctl_item_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_sph_monitoring_ctl_c(blk_ptr, c_buf)
!
      use ctl_data_sph_monitor_IO
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(sph_monitor_control), pointer :: smonitor_ctl
!
      call c_f_pointer(blk_ptr, smonitor_ctl)
      call write_sph_monitoring_ctl(smonitor_ctl, c_buf)
!
      end subroutine write_sph_monitoring_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_sph_monitoring_labels_c(hd_block, blk_ptr)
!
      use ctl_data_sph_monitor_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(sph_monitor_control), pointer :: smonitor_ctl
!
      call c_f_pointer(blk_ptr, smonitor_ctl)
      call init_sph_monitoring_labels(hd_block, smonitor_ctl)
!
      end subroutine init_sph_monitoring_labels_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_sph_mntr_IO_wrap
