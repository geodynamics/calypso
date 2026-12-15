!>@file  control_file_IO_wrapper.f90
!!       module control_file_IO_wrapper
!!
!!@author H. Matsui
!!@date   Programmed in Dec. 2026
!
!> @brief Constrol block IO selector
!!        between current file or external file
!!
!!@verbatim
!!      subroutine read_control_file(id_ctl, file_name,                 &
!!     &                             hd_block, ctl_item_c, c_buf,       &
!!     &                             read_control_block_loop_c,         &
!!     &                             init_control_block_label,          &
!!     &                             exit_block_flag)
!!        integer(kind = kint), intent(in) ::        id_ctl
!!        character(len=kchara), intent(in) ::       file_name
!!        character(len=kchara), intent(in) ::       hd_block
!!        type(c_ptr) ::                             ctl_item_c
!!        type(buffer_for_control), intent(inout) :: c_buf
!!        interface
!!          subroutine read_control_block_loop_c(id_ctl, hd_block,      &
!!       &                                       ctl_item_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) ::         id_ctl
!!            character(len = kchara), intent(in) ::      hd_block
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!            type(c_ptr) ::                              ctl_item_c
!!          end subroutine read_control_block_loop_c
!!          subroutine init_control_block_label(hd_block, ctl_item_c)
!!            use iso_c_binding
!!            use m_precision
!!            character(len = kchara), intent(in) :: hd_block
!!            type(c_ptr) ::                         ctl_item_c
!!          end subroutine init_control_block_label
!!          logical function exit_block_flag(ctl_item_c)
!!            use iso_c_binding
!!            type(c_ptr) :: ctl_item_c
!!          end function exit_block_flag
!!        end interface
!!
!!      subroutine write_control_file(id_ctl, file_name, ctl_item_c,    &
!!     &                              write_control_block)
!!        integer(kind = kint), intent(in) ::    id_ctl
!!        character(len = kchara), intent(in) :: file_name
!!        integer(kind = kint), intent(inout) :: level
!!        type(c_ptr) :: ctl_item_c
!!        interface
!!          subroutine write_control_block(id_ctl, ctl_item_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) ::       id_ctl
!!            type(buffer_for_control), intent(inout) :: c_buf
!!            type(c_ptr) ::                             ctl_item_c
!!          end subroutine write_control_block
!!        end interface
!!@endverbatim
      module control_file_IO_wrapper
!
      use iso_c_binding
      use m_precision
      use t_read_control_elements
!
      implicit none
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine read_control_file(id_ctl, file_name,                   &
     &                             hd_block, ctl_item_c, c_buf,         &
     &                             read_control_block_loop_c,           &
     &                             init_control_block_label,            &
     &                             exit_block_flag)
!
      use skip_comment_f
!
      integer(kind = kint), intent(in) ::        id_ctl
      character(len=kchara), intent(in) ::       file_name
      character(len=kchara), intent(in) ::       hd_block
      type(c_ptr) ::                             ctl_item_c
      type(buffer_for_control), intent(inout) :: c_buf
!
! Define the signature of the passed subroutine
      interface
        subroutine read_control_block_loop_c(id_ctl, hd_block,          &
     &                                       ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::         id_ctl
          character(len = kchara), intent(in) ::      hd_block
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) ::                              ctl_item_c
        end subroutine read_control_block_loop_c
!
        subroutine init_control_block_label(hd_block, ctl_item_c)
          use iso_c_binding
          use m_precision
          character(len = kchara), intent(in) :: hd_block
          type(c_ptr) ::                         ctl_item_c
        end subroutine init_control_block_label
!
        logical function exit_block_flag(ctl_item_c)
          use iso_c_binding
          type(c_ptr) :: ctl_item_c
        end function exit_block_flag
      end interface
!
!
      call init_control_block_label(hd_block, ctl_item_c)
!
      c_buf%level = c_buf%level + 1
      open(id_ctl, file=file_name, status='old')
      do
        call load_one_line_from_control(id_ctl, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_block_loop_c(id_ctl, hd_block,                &
     &                                 ctl_item_c, c_buf)
        if(exit_block_flag(ctl_item_c)) exit
      end do
      close(id_ctl)
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_file
!
!   --------------------------------------------------------------------
!
      subroutine read_control_file_o(id_ctl, file_name,                   &
     &                             hd_block, ctl_item_c, c_buf,         &
     &                             read_control_block_items,            &
     &                             init_control_block_label,            &
     &                             set_exit_block_flag,                 &
     &                             exit_block_flag)
!
      use skip_comment_f
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) ::        id_ctl
      character(len=kchara), intent(in) ::       file_name
      character(len=kchara), intent(in) ::       hd_block
      type(c_ptr) ::                             ctl_item_c
      type(buffer_for_control), intent(inout) :: c_buf
!
! Define the signature of the passed subroutine
      interface
        subroutine read_control_block_items(id_ctl,                     &
     &                                      ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::         id_ctl
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) ::                              ctl_item_c
        end subroutine read_control_block_items
!
        subroutine init_control_block_label(hd_block, ctl_item_c)
          use iso_c_binding
          use m_precision
          character(len=kchara), intent(in) :: hd_block
          type(c_ptr) ::                       ctl_item_c
        end subroutine init_control_block_label
!
        subroutine set_exit_block_flag(flag, ctl_item_c)
          use iso_c_binding
          logical, intent(in) :: flag
          type(c_ptr) ::         ctl_item_c
        end subroutine set_exit_block_flag
!
        logical function exit_block_flag(ctl_item_c)
          use iso_c_binding
          type(c_ptr) :: ctl_item_c
        end function exit_block_flag
      end interface
!
!
      call init_control_block_label(hd_block, ctl_item_c)
!
      c_buf%level = c_buf%level + 1
      open(id_ctl, file=file_name, status='old')
      do
        call load_one_line_from_control(id_ctl, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_block_loop(id_ctl, hd_block,                  &
     &                               ctl_item_c, c_buf,                 &
     &                               read_control_block_items,          &
     &                               set_exit_block_flag,               &
     &                               exit_block_flag)
        if(exit_block_flag(ctl_item_c)) exit
      end do
      close(id_ctl)
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_file_o
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine write_control_file(id_ctl, file_name, ctl_item_c,      &
     &                              write_control_block)
!
      use delete_data_files
!
      integer(kind = kint), intent(in) ::    id_ctl
      character(len = kchara), intent(in) :: file_name
      type(c_ptr) ::                         ctl_item_c
!
! Define the signature of the passed subroutine
      interface
        subroutine write_control_block(id_ctl, ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::       id_ctl
          type(buffer_for_control), intent(inout) :: c_buf
          type(c_ptr) ::                             ctl_item_c
        end subroutine write_control_block
      end interface
!
      type(buffer_for_control) :: c_buf
!
!
      if(check_file_exist(file_name)) then
        write(*,*) 'File ', trim(file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      c_buf%level = 0
      open(id_ctl, file = file_name)
      call write_control_block(id_ctl, ctl_item_c, c_buf)
      close(id_ctl)
!
      end subroutine write_control_file
!
! -----------------------------------------------------------------------
!
      end module control_file_IO_wrapper
