!>@file  control_block_IO_wrapper.f90
!!       module control_block_IO_wrapper
!!
!!@author H. Matsui
!!@date   Programmed in Dec. 2026
!
!> @brief Constrol block IO selector
!!        between current file or external file
!!
!!@verbatim
!!      subroutine read_control_block_loop(id_ctl, hd_block,            &
!!     &                                   ctl_item_c, c_buf,           &
!!     &                                   read_control_block_items,    &
!!     &                                   set_exit_block_flag,         &
!!     &                                   exit_block_flag)
!!        integer(kind = kint), intent(in) ::         id_ctl
!!        character(len=kchara), intent(in) ::        hd_block
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        type(c_ptr) ::                              ctl_item_c
!!        interface
!!          subroutine read_control_block_items(id_ctl,                 &
!!       &                                      ctl_item_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) ::         id_ctl
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!            type(c_ptr) ::                              ctl_item_c
!!          end subroutine read_control_block_items
!!          subroutine set_exit_block_flag(flag, ctl_item_c)
!!            use iso_c_binding
!!            logical, intent(in) :: flag
!!            type(c_ptr) ::         ctl_item_c
!!          end subroutine set_exit_block_flag
!!          logical function exit_block_flag(ctl_item_c)
!!            use iso_c_binding
!!            type(c_ptr) :: ctl_item_c
!!          end function exit_block_flag
!!        end interface
!!@endverbatim
      module control_block_IO_wrapper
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
      subroutine read_control_block_loop(id_ctl, hd_block,              &
     &                                   ctl_item_c, c_buf,             &
     &                                   read_control_block_items,      &
     &                                   set_exit_block_flag,           &
     &                                   exit_block_flag)
!
      use ctl_data_platforms_IO
      use skip_comment_f
!
      integer(kind = kint), intent(in) ::  id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) ::                              ctl_item_c
!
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
      if(exit_block_flag(ctl_item_c)) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      c_buf%level = c_buf%level + 1
      do
        call load_one_line_from_control(id_ctl, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_block_items(id_ctl, ctl_item_c, c_buf)
      end do
      call set_exit_block_flag(.TRUE., ctl_item_c)
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_block_loop
!
!   --------------------------------------------------------------------
!
      end module control_block_IO_wrapper
