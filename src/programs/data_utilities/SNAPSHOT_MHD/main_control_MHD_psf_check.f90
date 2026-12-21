!>@file   main_control_MHD_psf_check.f90
!!@brief  program control_MHD_w_psf_check
!!
!!@author H. Matsui
!!@date Programmed by by H. Matsui in July 2023
!
!>@brief  Main program to check control file for SPH_MHD
!!         with visualizers
!!         Input ontrol file: control_snapshot
!
      program control_MHD_w_psf_check
!
      use m_precision
!
      use t_ctl_data_MHD
      use t_ctl_data_sph_MHD_w_psf
      use t_read_control_elements
      use write_control_elements
!
      implicit none
!
!>      File name for control file
      character(len=kchara) :: MHD_ctl_name
      integer(kind = kint), parameter :: id_control_MHD = 11
!
      type(mhd_simulation_control) :: MHD_ctl1
      type(add_psf_sph_mhd_ctl) :: add_SMHD_ctl1
      type(buffer_for_control) :: c_buf1
!
!
      if(command_argument_count() .le. 0) then
        write(*,*) 'check_control_mhd CONTROL_FILE_NAME'
        stop
      end if
      call get_command_argument(1, MHD_ctl_name)
!
      call init_buffer_for_control(id_control_MHD, MHD_ctl_name,        &
     &                             izero, c_buf1)
      call read_control_4_sph_MHD_w_psf(MHD_ctl1, add_SMHD_ctl1,        &
     &                                  c_buf1)
      if(c_buf1%error_file) stop 'Missing control file'
      if(c_buf1%iend .gt. 0) stop 'Error in control file'
!
!
      call init_buffer_for_control(id_monitor, MHD_ctl_name,            &
     &                             izero, c_buf1)
      write(c_buf1%id_file,'(a)') '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! '
      write(c_buf1%id_file,'(a)') '!  Checked control data'
      write(c_buf1%id_file,'(a)') '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!! '
      call write_sph_mhd_ctl_w_psf(MHD_ctl1, add_SMHD_ctl1, c_buf1)
!
      stop '***** program finished *****'
!
      end program control_MHD_w_psf_check
