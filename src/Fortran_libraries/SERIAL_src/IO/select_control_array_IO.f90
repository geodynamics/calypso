!>@file   select_control_array_IO.f90
!!@brief  module select_control_array_IO
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control block array IO routines
!!
!!@verbatim
!!      subroutine sel_read_control_block_array(id_control, hd_block,   &
!!     &                                   ctl_array_c, c_buf,          &
!!     &                                   check_multi_ctl_block_c,     &
!!     &                                   num_control_array_c,         &
!!     &                                   alloc_multi_ctl_block_c,     &
!!     &                                   append_control_item_in_array,&
!!     &                                   sel_read_each_control_array)
!!      subroutine sel_write_control_block_array(id_control, hd_block,  &
!!     &                                   ctl_array_c, c_buf,          &
!!     &                                   check_multi_ctl_block_c,     &
!!     &                                   num_control_array_c,         &
!!     &                                   sel_write_each_control_array)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        type(c_ptr) :: ctl_array_c
!!        interface
!!          logical function check_multi_ctl_block_c(ctl_array_c)
!!            use iso_c_binding
!!            type(c_ptr) :: ctl_array_c
!!          end function check_multi_ctl_block_c
!!          function num_control_array_c(ctl_array_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint) :: num_control_array_c
!!            type(c_ptr) :: ctl_array_c
!!          end function num_control_array_c
!!          subroutine alloc_multi_ctl_block_c(nitem, ctl_array_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) :: nitem
!!            type(c_ptr) :: ctl_array_c
!!          end subroutine alloc_multi_ctl_block_c
!!          subroutine append_control_item_in_array(idx_in, hd_block,   &
!!       &                                          ctl_array_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) :: idx_in
!!            character(len=kchara), intent(in) :: hd_block
!!            type(c_ptr) :: ctl_array_c
!!          end subroutine append_control_item_in_array
!!          subroutine sel_read_each_control_array                      &
!!       &                                (index, id_control, hd_block, &
!!       &                                     ctl_array_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) ::  index
!!            integer(kind = kint), intent(in) ::  id_control
!!            character(len=kchara), intent(in) :: hd_block
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!            type(c_ptr) :: ctl_array_c
!!          end subroutine sel_read_each_control_array
!!        end interface
!!
!!      subroutine sel_write_control_block_array(id_control, hd_block,  &
!!     &                                   ctl_array_c, c_buf,          &
!!     &                                   check_multi_ctl_block_c,     &
!!     &                                   num_control_array_c,         &
!!     &                                   sel_write_each_control_array)
!!      subroutine sel_write_ctl_blk_single_array(id_control, hd_block, &
!!     &                                   ctl_array_c, c_buf,          &
!!     &                                   check_multi_ctl_block_c,     &
!!     &                                   sel_write_each_control_array)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        type(c_ptr) :: ctl_array_c
!!        interface
!!          logical function check_multi_ctl_block_c(ctl_array_c)
!!            use iso_c_binding
!!            type(c_ptr) :: ctl_array_c
!!          end function check_multi_ctl_block_c
!!          function num_control_array_c(ctl_array_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint) :: num_control_array_c
!!            type(c_ptr) :: ctl_array_c
!!          end function num_control_array_c
!!          subroutine sel_write_each_control_array                     &
!!       &                                (index, id_control, hd_block, &
!!       &                                     ctl_array_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) ::  index
!!            integer(kind = kint), intent(in) ::  id_control
!!            character(len=kchara), intent(in) :: hd_block
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!            type(c_ptr) :: ctl_array_c
!!          end subroutine sel_write_each_control_array
!!        end interface
!!@endverbatim
!
      module select_control_array_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
!
      use m_machine_parameter
      use t_read_control_elements
!
      implicit  none
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_control_block_array(id_control, hd_block,     &
     &                                   ctl_array_c, c_buf,            &
     &                                   check_multi_ctl_block_c,       &
     &                                   num_control_array_c,           &
     &                                   alloc_multi_ctl_block_c,       &
     &                                   append_control_item_in_array,  &
     &                                   sel_read_each_control_array)
!
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: ctl_array_c
!
      interface
        logical function check_multi_ctl_block_c(ctl_array_c)
          use iso_c_binding
          type(c_ptr) :: ctl_array_c
        end function check_multi_ctl_block_c
!
        function num_control_array_c(ctl_array_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint) :: num_control_array_c
          type(c_ptr) :: ctl_array_c
        end function num_control_array_c
!
        subroutine alloc_multi_ctl_block_c(nitem, ctl_array_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: nitem
          type(c_ptr) :: ctl_array_c
        end subroutine alloc_multi_ctl_block_c
!
        subroutine append_control_item_in_array(idx_in, hd_block,       &
     &                                          ctl_array_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: idx_in
          character(len=kchara), intent(in) :: hd_block
          type(c_ptr) :: ctl_array_c
        end subroutine append_control_item_in_array
!
        subroutine sel_read_each_control_array                          &
     &                                    (index, id_control, hd_block, &
     &                                     ctl_array_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::  index
          integer(kind = kint), intent(in) ::  id_control
          character(len=kchara), intent(in) :: hd_block
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) :: ctl_array_c
        end subroutine sel_read_each_control_array
      end interface
!
      integer(kind = kint) :: nitem_org, nitem_new
!
!
      if(check_array_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(check_multi_ctl_block_c(ctl_array_c)) return
      call alloc_multi_ctl_block_c(izero, ctl_array_c)
!
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_array_flag(c_buf, hd_block)) exit
!
        if(check_file_flag(c_buf, hd_block)                             &
     &      .or. check_begin_flag(c_buf, hd_block)) then
          nitem_org = num_control_array_c(ctl_array_c)
          call append_control_item_in_array(nitem_org, hd_block,        &
     &                                      ctl_array_c)
!
          nitem_new = num_control_array_c(ctl_array_c)
          call sel_read_each_control_array                              &
     &       (nitem_new, id_control, hd_block, ctl_array_c, c_buf)
           if(c_buf%error_file) return
        end if
      end do
!
      end subroutine sel_read_control_block_array
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_control_block_array(id_control, hd_block,    &
     &                                   ctl_array_c, c_buf,            &
     &                                   check_multi_ctl_block_c,       &
     &                                   num_control_array_c,           &
     &                                   sel_write_each_control_array)
!
      use write_control_elements
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: ctl_array_c
!
      interface
        logical function check_multi_ctl_block_c(ctl_array_c)
          use iso_c_binding
          type(c_ptr) :: ctl_array_c
        end function check_multi_ctl_block_c
!
        function num_control_array_c(ctl_array_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint) :: num_control_array_c
          type(c_ptr) :: ctl_array_c
        end function num_control_array_c
!
        subroutine sel_write_each_control_array                         &
     &                                    (index, id_control, hd_block, &
     &                                     ctl_array_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::  index
          integer(kind = kint), intent(in) ::  id_control
          character(len=kchara), intent(in) :: hd_block
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) :: ctl_array_c
        end subroutine sel_write_each_control_array
      end interface
!
      integer(kind = kint) :: i
!
!
      if(check_multi_ctl_block_c(ctl_array_c) .eqv. .FALSE.) return
      if(num_control_array_c(ctl_array_c) .le. 0) return
!
      c_buf%level = write_array_flag_for_ctl(id_control, c_buf%level,   &
     &                                       hd_block)
      do i = 1, num_control_array_c(ctl_array_c)
        call sel_write_each_control_array(i, id_control, hd_block,      &
     &                                    ctl_array_c, c_buf)
      end do
      c_buf%level = write_end_array_flag_for_ctl(id_control,            &
     &                                           c_buf%level, hd_block)
!
      end subroutine sel_write_control_block_array
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine sel_read_ctl_blk_single_array(id_control, hd_block,    &
     &                                   ctl_array_c, c_buf,            &
     &                                   check_multi_ctl_block_c,       &
     &                                   alloc_multi_ctl_block_c,       &
     &                                   append_control_item_in_array,  &
     &                                   sel_read_each_control_array)
!
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: ctl_array_c
!
      interface
        logical function check_multi_ctl_block_c(ctl_array_c)
          use iso_c_binding
          type(c_ptr) :: ctl_array_c
        end function check_multi_ctl_block_c
!
        subroutine alloc_multi_ctl_block_c(nitem, ctl_array_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: nitem
          type(c_ptr) :: ctl_array_c
        end subroutine alloc_multi_ctl_block_c
!
        subroutine append_control_item_in_array(idx_in, hd_block,       &
     &                                          ctl_array_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: idx_in
          character(len=kchara), intent(in) :: hd_block
          type(c_ptr) :: ctl_array_c
        end subroutine append_control_item_in_array
!
        subroutine sel_read_each_control_array                          &
     &                                    (index, id_control, hd_block, &
     &                                     ctl_array_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::  index
          integer(kind = kint), intent(in) ::  id_control
          character(len=kchara), intent(in) :: hd_block
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) :: ctl_array_c
        end subroutine sel_read_each_control_array
      end interface
!
!
      if(check_file_flag(c_buf, hd_block)                               &
     &     .or.  check_begin_flag(c_buf, hd_block)) then
        if(check_multi_ctl_block_c(ctl_array_c)) return
        call alloc_multi_ctl_block_c(izero, ctl_array_c)
        call append_control_item_in_array(izero, hd_block,              &
     &                                    ctl_array_c)
!
        call sel_read_each_control_array(iminus, id_control, hd_block,  &
     &                                   ctl_array_c, c_buf)
       if(c_buf%error_file) return
      end if
!
      end subroutine sel_read_ctl_blk_single_array
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_blk_single_array(id_control, hd_block,   &
     &                                   ctl_array_c, c_buf,            &
     &                                   check_multi_ctl_block_c,       &
     &                                   sel_write_each_control_array)
!
      use write_control_elements
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: ctl_array_c
!
      interface
        logical function check_multi_ctl_block_c(ctl_array_c)
          use iso_c_binding
          type(c_ptr) :: ctl_array_c
        end function check_multi_ctl_block_c
!
        subroutine sel_write_each_control_array                         &
     &                                    (index, id_control, hd_block, &
     &                                     ctl_array_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::  index
          integer(kind = kint), intent(in) ::  id_control
          character(len=kchara), intent(in) :: hd_block
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) :: ctl_array_c
        end subroutine sel_write_each_control_array
      end interface
!
!
      if(check_multi_ctl_block_c(ctl_array_c) .eqv. .FALSE.) return
      call sel_write_each_control_array(ione, id_control, hd_block,     &
     &                                  ctl_array_c, c_buf)
!
      end subroutine sel_write_ctl_blk_single_array
!
!   --------------------------------------------------------------------
!
      end module select_control_array_IO
