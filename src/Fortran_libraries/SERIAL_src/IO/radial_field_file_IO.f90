!> @file  radial_field_file_IO.f90
!!      module radial_field_file_IO
!!
!!@author  H. Matsui
!!@date Programmed in Oct., 2007
!!@date   modified in May, 2015
!
!>@brief Rountines for field file IO
!!
!!@verbatim
!!      subroutine write_step_radial_field_file(file_name, id_rank,     &
!!     &                                        t_IO, r_fld_IO)
!!        integer, intent(in) :: id_rank
!!        character(len=kchara), intent(in) :: file_name
!!        type(time_data), intent(in) :: t_IO
!!        type(radial_field_IO), intent(in) :: r_fld_IO
!!
!!      subroutine read_and_alloc_radial_fld_file(file_name, id_rank,   &
!!     &                                          r_fld_IO, iend)
!!        integer, intent(in) :: id_rank
!!        character(len=kchara), intent(in) :: file_name
!!        type(radial_field_IO), intent(inout) :: r_fld_IO
!!        integer(kind = kint), intent(inout) :: iend
!!
!!      subroutine read_step_radial_field_file(file_name, id_rank,      &
!!     &                                       t_IO, r_fld_IO, iend)
!!      subroutine read_and_alloc_step_radial_fld(file_name, id_rank,   &
!!     &                                          t_IO, r_fld_IO, iend)
!!      subroutine read_and_alloc_step_r_head(file_name, id_rank,       &
!!     &                                      t_IO, r_fld_IO, iend)
!!        integer, intent(in) :: id_rank
!!        character(len=kchara), intent(in) :: file_name
!!        type(time_data), intent(inout) :: t_IO
!!        type(radial_field_IO), intent(inout) :: r_fld_IO
!!        integer(kind = kint), intent(inout) :: iend
!!@endverbatim
!
      module radial_field_file_IO
!
      use m_precision
      use m_machine_parameter
!
      use t_time_data
      use t_radial_field_data_IO
!
      implicit none
!
!------------------------------------------------------------------
!
      contains
!
!------------------------------------------------------------------
!
      subroutine write_step_radial_field_file(file_name, id_rank,       &
     &                                        t_IO, r_fld_IO)
!
      use transfer_to_long_integers
      use time_data_IO
      use radial_field_data_IO
!
      integer, intent(in) :: id_rank
      character(len=kchara), intent(in) :: file_name
!
      type(time_data), intent(in) :: t_IO
      type(radial_field_IO), intent(in) :: r_fld_IO
!
!
      if(id_rank.eq.0 .or. i_debug .gt. 0) then
        write(*,*) 'Write ascii data file: ', trim(file_name)
      end if
!
      open(id_r_fld_file, file = file_name, form = 'formatted')
!
      call write_step_data(id_r_fld_file, id_rank, t_IO)
      call write_radial_field_data                                      &
     &   (id_r_fld_file, cast_long(r_fld_IO%nri_IO),                    &
     &    r_fld_IO%num_r_fld_IO, r_fld_IO%ntot_r_comp_IO,               &
     &    r_fld_IO%num_r_comp_IO, r_fld_IO%radial_fld_name,             &
     &    r_fld_IO%l_radial_field, r_fld_IO%m_radial_field,             &
     &    r_fld_IO%radial_fld_IO)
!
      close (id_r_fld_file)
!
      end subroutine write_step_radial_field_file
!
!------------------------------------------------------------------
!------------------------------------------------------------------
!
      subroutine read_and_alloc_radial_fld_file(file_name, id_rank,     &
     &                                          r_fld_IO, iend)
!
      use skip_comment_f
      use transfer_to_long_integers
      use radial_field_data_IO
      use cal_minmax_and_stacks
!
      integer, intent(in) :: id_rank
      character(len=kchara), intent(in) :: file_name
      type(radial_field_IO), intent(inout) :: r_fld_IO
      integer(kind = kint), intent(inout) :: iend
!
      character(len=255) :: character_4_read
!
!
      if(id_rank.eq.0 .or. i_debug .gt. 0) then
        write(*,*) 'Read ascii data file: ', trim(file_name)
      end if
!
      open(id_r_fld_file, file = file_name, form = 'formatted')
!
      call skip_comment(id_r_fld_file, character_4_read, iend)
      if(iend .gt. 0) return
      read(character_4_read,*) r_fld_IO%nri_IO, r_fld_IO%num_r_fld_IO
!
      call dealloc_radial_fld_name_IO(r_fld_IO)
      read(id_r_fld_file,*)                                             &
     &      r_fld_IO%num_r_comp_IO(1:r_fld_IO%num_r_fld_IO)
!
      call s_cal_total_and_stacks                                       &
     &   (r_fld_IO%num_r_fld_IO, r_fld_IO%num_r_comp_IO, izero,         &
     &    r_fld_IO%istack_r_comp_IO, r_fld_IO%ntot_r_comp_IO)
      call dealloc_radial_fld_data_IO(r_fld_IO)
!
      call read_radial_field_data                                       &
     &   (id_r_fld_file, cast_long(r_fld_IO%nri_IO),                    &
     &    r_fld_IO%num_r_fld_IO, r_fld_IO%ntot_r_comp_IO,               &
     &    r_fld_IO%num_r_comp_IO, r_fld_IO%radial_fld_name,             &
     &    r_fld_IO%l_radial_field, r_fld_IO%m_radial_field,             &
     &    r_fld_IO%radial_fld_IO, iend)
      if(iend .gt. 0) return
      close (id_r_fld_file)
!
      end subroutine read_and_alloc_radial_fld_file
!
!------------------------------------------------------------------
!------------------------------------------------------------------
!
      subroutine read_step_radial_field_file(file_name, id_rank,        &
     &                                       t_IO, r_fld_IO, iend)
!
      use skip_comment_f
      use transfer_to_long_integers
      use time_data_IO
      use radial_field_data_IO
!
      integer, intent(in) :: id_rank
      character(len=kchara), intent(in) :: file_name
!
      type(time_data), intent(inout) :: t_IO
      type(radial_field_IO), intent(inout) :: r_fld_IO
      integer(kind = kint), intent(inout) :: iend
!
      character(len=255) :: character_4_read
!
!
      if(id_rank.eq.0 .or. i_debug .gt. 0) then
        write(*,*) 'Read ascii data file: ', trim(file_name)
      end if
!
      open(id_r_fld_file, file = file_name, form = 'formatted')
!
      call read_step_data(id_r_fld_file, t_IO, iend)
      if(iend .gt. 0) return
!
      call skip_comment(id_r_fld_file, character_4_read, iend)
      if(iend .gt. 0) return
      read(character_4_read,*) r_fld_IO%nri_IO, r_fld_IO%num_r_fld_IO
      read(id_r_fld_file,*)                                             &
     &               r_fld_IO%num_r_comp_IO(1:r_fld_IO%num_r_fld_IO)
!
      call read_radial_field_data                                       &
     &   (id_r_fld_file, cast_long(r_fld_IO%nri_IO),                    &
     &    r_fld_IO%num_r_fld_IO, r_fld_IO%ntot_r_comp_IO,               &
     &    r_fld_IO%num_r_comp_IO, r_fld_IO%radial_fld_name,             &
     &    r_fld_IO%l_radial_field, r_fld_IO%m_radial_field,             &
     &    r_fld_IO%radial_fld_IO, iend)
      if(iend .gt. 0) return
      close (id_r_fld_file)
!
      end subroutine read_step_radial_field_file
!
!------------------------------------------------------------------
!
      subroutine read_and_alloc_step_radial_fld(file_name, id_rank,     &
     &                                          t_IO, r_fld_IO, iend)
!
      use skip_comment_f
      use transfer_to_long_integers
      use time_data_IO
      use radial_field_data_IO
      use cal_minmax_and_stacks
!
      integer, intent(in) :: id_rank
      character(len=kchara), intent(in) :: file_name
!
      type(time_data), intent(inout) :: t_IO
      type(radial_field_IO), intent(inout) :: r_fld_IO
      integer(kind = kint), intent(inout) :: iend
!
      character(len=255) :: character_4_read
!
!
      if(id_rank.eq.0 .or. i_debug .gt. 0) then
        write(*,*) 'Read ascii data file: ', trim(file_name)
      end if
!
      open(id_r_fld_file, file = file_name, form = 'formatted')
!
      call read_step_data(id_r_fld_file, t_IO, iend)
      if(iend .gt. 0) return
!
      call skip_comment(id_r_fld_file, character_4_read, iend)
      if(iend .gt. 0) return
      read(character_4_read,*) r_fld_IO%nri_IO, r_fld_IO%num_r_fld_IO
!
      call dealloc_radial_fld_name_IO(r_fld_IO)
      read(id_r_fld_file,*)                                             &
     &         r_fld_IO%num_r_comp_IO(1:r_fld_IO%num_r_fld_IO)
!
      call s_cal_total_and_stacks                                       &
     &   (r_fld_IO%num_r_fld_IO, r_fld_IO%num_r_comp_IO, izero,         &
     &    r_fld_IO%istack_r_comp_IO, r_fld_IO%ntot_r_comp_IO)
      call dealloc_radial_fld_data_IO(r_fld_IO)
!
      call read_radial_field_data                                       &
     &   (id_r_fld_file, cast_long(r_fld_IO%nri_IO),                    &
     &    r_fld_IO%num_r_fld_IO, r_fld_IO%ntot_r_comp_IO,               &
     &    r_fld_IO%num_r_comp_IO, r_fld_IO%radial_fld_name,             &
     &    r_fld_IO%l_radial_field, r_fld_IO%m_radial_field,             &
     &    r_fld_IO%radial_fld_IO, iend)
      if(iend .gt. 0) return
      close (id_r_fld_file)
!
      end subroutine read_and_alloc_step_radial_fld
!
!------------------------------------------------------------------
!
      subroutine read_and_alloc_step_r_head(file_name, id_rank,         &
     &                                      t_IO, r_fld_IO, iend)
!
      use skip_comment_f
      use transfer_to_long_integers
      use time_data_IO
      use radial_field_data_IO
      use cal_minmax_and_stacks
!
      integer, intent(in) :: id_rank
      character(len=kchara), intent(in) :: file_name
!
      type(time_data), intent(inout) :: t_IO
      type(radial_field_IO), intent(inout) :: r_fld_IO
      integer(kind = kint), intent(inout) :: iend
!
      character(len=255) :: character_4_read
!
!
      if(id_rank.eq.0 .or. i_debug .gt. 0) then
        write(*,*) 'Read ascii data file: ', trim(file_name)
      end if
!
      open(id_r_fld_file, file = file_name, form = 'formatted')
!
      call read_step_data(id_r_fld_file, t_IO, iend)
      if(iend .gt. 0) return
!
      call skip_comment(id_r_fld_file, character_4_read, iend)
      if(iend .gt. 0) return
      read(character_4_read,*) r_fld_IO%nri_IO, r_fld_IO%num_r_fld_IO
!
      call dealloc_radial_fld_name_IO(r_fld_IO)
      read(id_r_fld_file,*)                                             &
     &      r_fld_IO%num_r_comp_IO(1:r_fld_IO%num_r_fld_IO)
!
      call s_cal_total_and_stacks                                       &
     &   (r_fld_IO%num_r_fld_IO, r_fld_IO%num_r_comp_IO, izero,         &
     &    r_fld_IO%istack_r_comp_IO, r_fld_IO%ntot_r_comp_IO)
!
      call read_radial_field_name(id_r_fld_file,                        &
     &    cast_long(r_fld_IO%nri_IO), r_fld_IO%num_r_fld_IO,            &
     &    r_fld_IO%num_r_comp_IO, r_fld_IO%radial_fld_name,             &
     &    r_fld_IO%l_radial_field, r_fld_IO%m_radial_field, iend)
      if(iend .gt. 0) return
      close (id_r_fld_file)
!
      end subroutine read_and_alloc_step_r_head
!
!------------------------------------------------------------------
!
      end module radial_field_file_IO
