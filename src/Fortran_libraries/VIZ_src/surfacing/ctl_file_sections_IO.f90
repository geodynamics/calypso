!>@file   ctl_file_sections_IO.f90
!!@brief  module ctl_file_sections_IO
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for cross sections
!!
!!@verbatim
!!      subroutine read_files_4_psf_ctl(id_control, hd_block,           &
!!     &                                psf_ctls, c_buf)
!!      subroutine sel_read_control_4_psf_file(id_control, hd_block,    &
!!     &          icount, file_name, psf_ctl_struct, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        integer(kind = kint), intent(in) :: icount
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len = kchara), intent(inout) :: file_name
!!        type(section_controls), intent(inout) :: psf_ctls
!!        type(psf_ctl), intent(inout) :: psf_ctl_struct
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine write_files_4_psf_ctl                                &
!!     &         (id_control, hd_block, psf_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: file_name
!!        character(len=kchara), intent(in) :: hd_block
!!        type(section_controls), intent(in) :: psf_ctls
!!        type(psf_ctl), intent(in) :: psf_ctl_struct
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array cross_section_ctl
!!      file   cross_section_ctl   'ctl_psf_eq'
!!    end array cross_section_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module ctl_file_sections_IO
!
      use m_precision
!
      use m_machine_parameter
      use t_control_data_4_psf
      use t_control_data_sections
!
      implicit  none
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_files_4_psf_ctl(id_control, hd_block,             &
     &                                psf_ctls, c_buf)
!
      use ctl_data_sections_IO_wrap
!
      use t_read_control_elements
      use ctl_data_section_IO
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(section_controls), intent(inout) :: psf_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: n_append
!
!
      if(check_array_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(allocated(psf_ctls%psf_ctl_struct)) return
      psf_ctls%num_psf_ctl = 0
      call alloc_psf_ctl_stract(psf_ctls)
!
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_array_flag(c_buf, hd_block)) exit
!
        if(check_file_flag(c_buf, hd_block)                             &
     &      .or. check_begin_flag(c_buf, hd_block)) then
          n_append = psf_ctls%num_psf_ctl
          call append_section_control(n_append, hd_block, psf_ctls)
!
          call sel_reads_ctl_sectioninig                                &
     &       (psf_ctls%num_psf_ctl, id_control, hd_block,               &
     &        psf_ctls%fname_psf_ctl(psf_ctls%num_psf_ctl),             &
     &        psf_ctls%psf_ctl_struct(psf_ctls%num_psf_ctl), c_buf)
           if(c_buf%error_file) return
        end if
      end do
!
      end subroutine read_files_4_psf_ctl
!
!   --------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine write_files_4_psf_ctl(id_control, hd_block,            &
     &                                 psf_ctls, c_buf)
!
      use write_control_elements
      use ctl_data_sections_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(section_controls), intent(in) :: psf_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: i
!
      c_buf%level = write_array_flag_for_ctl(id_control, c_buf%level,   &
     &                                       hd_block)
      do i = 1, psf_ctls%num_psf_ctl
        write(*,'(3a,i4)', ADVANCE='NO') '!  ', trim(hd_block),         &
     &                                   ' No. ', i
        call sel_write_ctl_sectioning(i, id_control, hd_block,          &
     &      psf_ctls%fname_psf_ctl(i), psf_ctls%psf_ctl_struct(i),      &
     &      c_buf)
      end do
      c_buf%level = write_end_array_flag_for_ctl(id_control,            &
     &                                           c_buf%level, hd_block)
!
      end subroutine write_files_4_psf_ctl
!
!   --------------------------------------------------------------------
!
      end module ctl_file_sections_IO
