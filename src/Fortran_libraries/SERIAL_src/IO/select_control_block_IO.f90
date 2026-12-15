!>@file  select_control_block_IO.f90
!!       module select_control_block_IO
!!
!!@author H. Matsui
!!@date   Programmed in Dec. 2026
!
!> @brief Constrol block IO selector
!!        between current file or external file
!!
!!@verbatim
!!      subroutine select_read_control_block(icount, id_ctl, hd_block,  &
!!     &                                   file_name, ctl_item_c, c_buf,&
!!     &                                   read_control_file_c,         &
!!     &                                   read_control_block_loop_c)
!!        integer(kind = kint), intent(in) ::         icount
!!        integer(kind = kint), intent(in) ::         id_ctl
!!        character(len=kchara), intent(in) ::        hd_block
!!        character(len = kchara), intent(inout) ::   file_name
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        type(c_ptr) ::                              ctl_item_c
!!        interface
!!          subroutine read_control_file_c(id_ctl, file_name,           &
!!       &                                 hd_block, ctl_item_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) ::    id_ctl
!!            character(len = kchara), intent(in) :: hd_block
!!            character(len = kchara), intent(in) :: file_name
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!            type(c_ptr) ::                         ctl_item_c
!!          end subroutine read_control_file_c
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
!!        end interface
!!
!!      subroutine select_write_control_block(icount, id_ctl, hd_block, &
!!     &                                   file_name, ctl_item_c, c_buf,&
!!     &                                   write_control_block,         &
!!     &                                   exit_block_flag)
!!        integer(kind = kint), intent(in) ::         icount
!!        integer(kind = kint), intent(in) ::         id_ctl
!!        character(len=kchara), intent(in) ::        hd_block
!!        character(len = kchara), intent(in) ::      file_name
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        type(c_ptr) ::                         ctl_item_c
!!        interface
!!          subroutine write_control_block(id_ctl, ctl_item_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) ::    id_ctl
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!            type(c_ptr) :: ctl_item_c
!!          end subroutine write_control_block
!!          logical function exit_block_flag(ctl_item_c)
!!            use iso_c_binding
!!            type(c_ptr) :: ctl_item_c
!!          end function exit_block_flag
!!        end interface
!!@endverbatim
      module select_control_block_IO
!
      use iso_c_binding
      use m_precision
      use m_constants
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
      subroutine select_read_control_block(icount, id_ctl, hd_block,    &
     &                                   file_name, ctl_item_c, c_buf,  &
     &                                   read_control_file_c,           &
     &                                   read_control_block_loop_c)
!
      use m_precision
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) ::         icount
      integer(kind = kint), intent(in) ::         id_ctl
      character(len=kchara), intent(in) ::        hd_block
      character(len = kchara), intent(inout) ::   file_name
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) ::                              ctl_item_c
!
!
! Define the signature of the passed subroutine
      interface
        subroutine read_control_file_c(id_ctl, file_name,               &
     &                                 hd_block, ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::    id_ctl
          character(len = kchara), intent(in) :: hd_block
          character(len = kchara), intent(in) :: file_name
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) ::                         ctl_item_c
        end subroutine read_control_file_c
!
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
      end interface
!
      integer(kind = kint) :: id_new
!
!
      if(check_file_flag(c_buf, hd_block)) then
        file_name = third_word(c_buf)
        call write_read_ctl_file_message(hd_block, icount, c_buf%level, &
     &                                   file_name, c_buf%error_file)
        if(c_buf%error_file) return
!
        id_new = id_ctl + 2
        call read_control_file_c(id_new, file_name,                     &
     &                           hd_block, ctl_item_c, c_buf)
        if(c_buf%error_file) return
      else if(check_begin_flag(c_buf, hd_block)) then
        file_name = 'NO_FILE'
!
        call write_included_message(hd_block, icount, c_buf%level)
        call read_control_block_loop_c(id_ctl, hd_block,                &
     &                                 ctl_item_c, c_buf)
        if(c_buf%error_file) return
      end if
!
      end subroutine select_read_control_block
!
!   --------------------------------------------------------------------
!
      subroutine select_read_control_block_o(icount, id_ctl, hd_block,    &
     &                                   file_name, ctl_item_c, c_buf,  &
     &                                   read_control_block_items,      &
     &                                   init_control_block_label,      &
     &                                   set_exit_block_flag,           &
     &                                   exit_block_flag)
!
      use m_precision
      use write_control_elements
      use skip_comment_f
      use control_block_IO_wrapper
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) ::         icount
      integer(kind = kint), intent(in) ::         id_ctl
      character(len=kchara), intent(in) ::        hd_block
      character(len = kchara), intent(inout) ::   file_name
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) ::                              ctl_item_c
!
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
      integer(kind = kint) :: id_new
!
!
      if(check_file_flag(c_buf, hd_block)) then
        file_name = third_word(c_buf)
        call write_read_ctl_file_message(hd_block, icount, c_buf%level, &
     &                                   file_name, c_buf%error_file)
        if(c_buf%error_file) return
!
        id_new = id_ctl + 2
        call read_control_file_o(id_new, file_name,                       &
     &                         hd_block, ctl_item_c, c_buf,             &
     &                         read_control_block_items,                &
     &                         init_control_block_label,                &
     &                         set_exit_block_flag,                     &
     &                         exit_block_flag)
        if(c_buf%error_file) return
      else if(check_begin_flag(c_buf, hd_block)) then
        file_name = 'NO_FILE'
!
        call write_included_message(hd_block, icount, c_buf%level)
        call read_control_block_loop(id_ctl, hd_block,                  &
     &                               ctl_item_c, c_buf,                 &
     &                               read_control_block_items,          &
     &                               set_exit_block_flag,               &
     &                               exit_block_flag)
        if(c_buf%error_file) return
      end if
!
      end subroutine select_read_control_block_o
!
!   --------------------------------------------------------------------
!
      subroutine select_write_control_block(icount, id_ctl, hd_block,   &
     &                                   file_name, ctl_item_c, c_buf,  &
     &                                   write_control_block,           &
     &                                   exit_block_flag)
!
      use m_precision
      use write_control_elements
      use skip_comment_f
      use control_block_IO_wrapper
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) ::    icount
      integer(kind = kint), intent(in) ::    id_ctl
      character(len=kchara), intent(in) ::   hd_block
      character(len = kchara), intent(in) :: file_name
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) ::                         ctl_item_c
!
      interface
        subroutine write_control_block(id_ctl, ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::    id_ctl
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) :: ctl_item_c
        end subroutine write_control_block
!
        logical function exit_block_flag(ctl_item_c)
          use iso_c_binding
          type(c_ptr) :: ctl_item_c
        end function exit_block_flag
      end interface
!
!
      if(exit_block_flag(ctl_item_c) .eqv. .FALSE.) return
      call write_multi_ctl_file_message(hd_block, icount, izero)
      if(no_file_flag(file_name)) then
        write(*,'(a)') ' is included.'
        call write_control_block(id_ctl, ctl_item_c, c_buf)
      else if(id_ctl .eq. id_monitor) then
        write(*,'(2a)') ' should be written to file ... ',              &
     &                 trim(file_name)
        call write_control_block(id_ctl, ctl_item_c, c_buf)
      else
        write(*,'(2a)') ' is written to file ... ', trim(file_name)
        call write_file_name_for_ctl_line(id_ctl, c_buf%level,          &
     &                                    hd_block, file_name)
        call write_control_file((id_ctl+2), file_name, ctl_item_c,      &
     &                          write_control_block)
      end if
!
      end subroutine select_write_control_block
!
!   --------------------------------------------------------------------
!
      end module select_control_block_IO
