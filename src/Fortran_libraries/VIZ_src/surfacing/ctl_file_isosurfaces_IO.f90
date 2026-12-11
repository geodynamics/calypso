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
!!      subroutine sel_read_control_4_iso_file(id_control, hd_block,    &
!!     &          file_name, iso_ctl_struct, c_buf, error_file)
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
!!      subroutine sel_write_control_4_iso_file(id_control, hd_block,   &
!!     &          file_name, iso_ctl_struct, level)
!!      subroutine write_control_4_iso_file                             &
!!     &         (id_control, file_name, hd_block, iso_ctl_struct)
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
!     Top level
      character(len=kchara), parameter                                  &
     &             :: hd_isosurf_ctl = 'isosurface_ctl'
      character(len=kchara), parameter                                  &
     &             :: hd_iso_ctl = 'isosurf_rendering'
      private :: hd_isosurf_ctl, hd_iso_ctl
!
      private :: read_control_4_iso_file
      private :: sel_write_control_4_iso_file
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_files_4_iso_ctl(id_control, hd_block,             &
     &                                iso_ctls, c_buf, error_file)
!
      use t_read_control_elements
      use ctl_data_isosurface_IO
      use skip_comment_f
      use write_control_elements
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(isosurf_controls), intent(inout) :: iso_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
      logical, intent(inout) :: error_file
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
          call write_multi_ctl_file_message                             &
     &       (hd_block, iso_ctls%num_iso_ctl, c_buf%level)
          call sel_read_control_4_iso_file(id_control, hd_block,        &
     &        iso_ctls%fname_iso_ctl(iso_ctls%num_iso_ctl),             &
     &        iso_ctls%iso_ctl_struct(iso_ctls%num_iso_ctl),            &
     &        c_buf, error_file)
          if(error_file) return
        end if
      end do
!
      end subroutine read_files_4_iso_ctl
!
!   --------------------------------------------------------------------
!
      subroutine sel_read_control_4_iso_file(id_control, hd_block,      &
     &          file_name, iso_ctl_struct, c_buf, error_file)
!
      use t_read_control_elements
      use ctl_data_isosurface_IO
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len = kchara), intent(inout) :: file_name
      type(iso_ctl), intent(inout) :: iso_ctl_struct
      type(buffer_for_control), intent(inout)  :: c_buf
      logical, intent(inout) :: error_file
!
!
      if(check_file_flag(c_buf, hd_block)) then
        file_name = third_word(c_buf)
!
        call check_write_ctl_file_message(file_name, error_file)
        if(error_file) return
!
        call read_control_4_iso_file((id_control+2), file_name,         &
     &      hd_block, iso_ctl_struct, c_buf, error_file)
        if(error_file) return
      else if(check_begin_flag(c_buf, hd_block)) then
        file_name = 'NO_FILE'
!
        write(*,'(a)') ' is included'
        call s_read_iso_control_data(id_control, hd_block,              &
     &                               iso_ctl_struct, c_buf, error_file)
        if(error_file) return
      end if
!
      end subroutine sel_read_control_4_iso_file
!
!   --------------------------------------------------------------------
!
      subroutine read_control_4_iso_file(id_control, file_name,         &
     &          hd_block, iso_ctl_struct, c_buf, error_file)
!
      use t_read_control_elements
      use t_control_data_4_iso
      use ctl_data_isosurface_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
      type(iso_ctl), intent(inout) :: iso_ctl_struct
      type(buffer_for_control), intent(inout) :: c_buf
      logical, intent(inout) :: error_file
!
!
      c_buf%level = c_buf%level + 1
      open(id_control, file=file_name, status='old')
!
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call s_read_iso_control_data(id_control, hd_block,              &
     &                               iso_ctl_struct, c_buf, error_file)
        if(error_file) return
!
        call s_read_iso_control_data(id_control, hd_isosurf_ctl,        &
     &                               iso_ctl_struct, c_buf, error_file)
        if(error_file) return
!
        call s_read_iso_control_data(id_control, hd_iso_ctl,            &
     &                               iso_ctl_struct, c_buf, error_file)
        if(error_file) return
        if(iso_ctl_struct%i_iso_ctl .gt. 0) exit
      end do
      close(id_control)
!
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_4_iso_file
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine write_files_4_iso_ctl(id_control, hd_block,            &
     &                                 iso_ctls, c_buf)
!
      use write_control_elements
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
        write(*,'(3a,i4)', ADVANCE='NO') '! ', trim(hd_block),          &
     &                                   ' No. ', i
        call sel_write_control_4_iso_file                               &
     &     (id_control, hd_block, iso_ctls%fname_iso_ctl(i),            &
     &      iso_ctls%iso_ctl_struct(i), c_buf)
      end do
!
      c_buf%level = write_end_array_flag_for_ctl(id_control,            &
     &                                           c_buf%level, hd_block)
!
      end subroutine write_files_4_iso_ctl
!
!   --------------------------------------------------------------------
!
      subroutine sel_write_control_4_iso_file(id_control, hd_block,     &
     &          file_name, iso_ctl_struct, c_buf)
!
      use t_read_control_elements
      use write_control_elements
      use ctl_data_isosurface_IO
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
      type(iso_ctl), intent(in) :: iso_ctl_struct
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(no_file_flag(file_name)) then
        write(*,'(a)') ' is included.'
        call write_iso_control_data(id_control, hd_block,               &
     &                              iso_ctl_struct, c_buf)
      else if(id_control .eq. id_monitor) then
        write(*,'(2a)')                                                 &
     &            ' should be written to file ... ', trim(file_name)
        call write_iso_control_data(id_control, hd_block,               &
     &                              iso_ctl_struct, c_buf)
      else
        write(*,'(3a)')  trim(hd_block),                                &
     &            ' is written to file ... ', trim(file_name)
        call write_file_name_for_ctl_line(id_control, c_buf%level,      &
     &                                    hd_block, file_name)
        call write_control_4_iso_file((id_control+2), file_name,        &
     &                                hd_block, iso_ctl_struct)
      end if
!
      end subroutine sel_write_control_4_iso_file
!
!   --------------------------------------------------------------------
!
      subroutine write_control_4_iso_file                               &
     &         (id_control, file_name, hd_block, iso_ctl_struct)
!
      use t_read_control_elements
      use t_control_data_4_iso
      use ctl_data_isosurface_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
      type(iso_ctl), intent(in) :: iso_ctl_struct
!
      type(buffer_for_control) :: c_buf1
!
!
      c_buf1%level = 0
      open(id_control, file=file_name)
      call write_iso_control_data(id_control, hd_block,                 &
     &                            iso_ctl_struct, c_buf1)
      close(id_control)
!
      end subroutine write_control_4_iso_file
!
!  ---------------------------------------------------------------------
!
      end module ctl_file_isosurfaces_IO
