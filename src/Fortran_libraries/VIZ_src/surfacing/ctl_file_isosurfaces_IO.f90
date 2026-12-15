!>@file   ctl_file_isosurfaces_IO.f90
!!@brief  module ctl_file_isosurfaces_IO
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for isosurfaces
!!
!!@verbatim
!!      subroutine read_files_4_iso_ctl(id_control, hd_block,           &
!!     &                                iso_ctls, c_buf, error_file)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len = kchara), intent(inout) :: file_name
!!        type(isosurf_controls), intent(inout) :: iso_ctls
!!        type(iso_ctl), intent(inout) :: iso_ctl_struct
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine write_files_4_iso_ctl(id_control, hd_block,          &
!!     &                                 iso_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: file_name
!!        character(len=kchara), intent(in) :: hd_block
!!        type(isosurf_controls), intent(in) :: iso_ctls
!!        type(iso_ctl), intent(in) :: iso_ctl_struct
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array isosurface_ctl     2
!!      file   isosurface_ctl   'ctl_iso_p_n1e4'
!!      file   isosurface_ctl   'ctl_iso_p_p1e4'
!!    end array isosurface_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module ctl_file_isosurfaces_IO
!
      use m_precision
!
      use m_machine_parameter
      use t_control_data_4_iso
      use t_control_data_isosurfaces
!
      implicit  none
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_files_4_iso_ctl(id_control, hd_block,             &
     &                                iso_ctls, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
      use write_control_elements
      use ctl_data_isosurface_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(isosurf_controls), intent(inout) :: iso_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: n_append
!
      if(check_array_flag(c_buf, hd_block) .eqv. .FALSE.) return
      call alloc_iso_ctl_stract(iso_ctls)
!
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_array_flag(c_buf, hd_block)) exit
!
        if(check_file_flag(c_buf, hd_block)                             &
     &      .or. check_begin_flag(c_buf, hd_block)) then
          n_append = iso_ctls%num_iso_ctl
          call append_isosurface_control(n_append, hd_block, iso_ctls)
!
          call sel_read_ctl_file_isosurface                             &
     &       (iso_ctls%num_iso_ctl, id_control, hd_block,               &
     &        iso_ctls%fname_iso_ctl(iso_ctls%num_iso_ctl),             &
     &        iso_ctls%iso_ctl_struct(iso_ctls%num_iso_ctl), c_buf)
          if(c_buf%error_file) return
        end if
      end do
!
      end subroutine read_files_4_iso_ctl
!
!   --------------------------------------------------------------------
!
      subroutine write_files_4_iso_ctl(id_control, hd_block,            &
     &                                 iso_ctls, c_buf)
!
      use write_control_elements
      use ctl_data_isosurface_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(isosurf_controls), intent(in) :: iso_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: i
!
      c_buf%level = write_array_flag_for_ctl(id_control,                &
     &                                       c_buf%level, hd_block)
!
      do i = 1, iso_ctls%num_iso_ctl
        call sel_write_ctl_file_isosurface(i, id_control, hd_block,     &
     &      iso_ctls%fname_iso_ctl(i), iso_ctls%iso_ctl_struct(i),      &
     &      c_buf)
      end do
!
      c_buf%level = write_end_array_flag_for_ctl(id_control,            &
     &                                           c_buf%level, hd_block)
!
      end subroutine write_files_4_iso_ctl
!
!   --------------------------------------------------------------------
!
      end module ctl_file_isosurfaces_IO
