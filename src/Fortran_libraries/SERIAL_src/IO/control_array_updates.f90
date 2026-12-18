!>@file  control_array_updates.f90
!!       module control_array_updates
!!
!!@author H. Matsui
!!@date   Programmed in Dec. 2026
!
!> @brief append or delete control item in control array
!!
!!@verbatim
!!      subroutine append_control_item_in_array(idx_in, hd_block,       &
!!     &                                      ctl_item_c, tmp_item_c,   &
!!     &                                      num_control_array_c,      &
!!     &                                      alloc_multi_ctl_block_c,  &
!!     &                                      dealloc_multi_ctl_block_c,&
!!     &                                      init_one_ctl_block_c,     &
!!     &                                      dup_multi_ctl_block_c)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(c_ptr) :: ctl_item_c
!!        type(c_ptr) :: tmp_item_c
!!        interface
!!          function num_control_array_c(ctl_item_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint) :: num_control_array_c
!!            type(c_ptr) :: ctl_item_c
!!          end function num_control_array_c
!!          subroutine alloc_multi_ctl_block_c(nitem, ctl_item_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) :: nitem
!!            type(c_ptr) :: ctl_item_c
!!          end subroutine alloc_multi_ctl_block_c
!!          subroutine dealloc_multi_ctl_block_c(ctl_item_c)
!!            use iso_c_binding
!!            type(c_ptr) :: ctl_item_c
!!          end subroutine dealloc_multi_ctl_block_c
!!          subroutine init_one_ctl_block_c(idx, hd_block, ctl_item_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) :: idx
!!            character(len=kchara), intent(in) :: hd_block
!!            type(c_ptr) :: ctl_item_c
!!          end subroutine init_one_ctl_block_c
!!          subroutine dup_multi_ctl_block_c(ist_org, ist_new, nitem,   &
!!       &                                   org_ptr, new_ptr)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!            type(c_ptr) :: org_ptr, new_ptr
!!          end subroutine dup_multi_ctl_block_c
!!        end interface
!!
!!      subroutine delete_control_item_in_array                         &
!!     &                                (idx_in, ctl_item_c, tmp_item_c,&
!!     &                                      num_control_array_c,      &
!!     &                                      alloc_multi_ctl_block_c,  &
!!     &                                      dealloc_multi_ctl_block_c,&
!!     &                                      dup_multi_ctl_block_c)
!!        integer(kind = kint), intent(in) :: idx_in
!!        type(c_ptr) :: ctl_item_c
!!        type(c_ptr) :: tmp_item_c
!!        interface
!!          function num_control_array_c(ctl_item_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint) :: num_control_array_c
!!            type(c_ptr) :: ctl_item_c
!!          end function num_control_array_c
!!          subroutine alloc_multi_ctl_block_c(nitem, ctl_item_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) :: nitem
!!            type(c_ptr) :: ctl_item_c
!!          end subroutine alloc_multi_ctl_block_c
!!          subroutine dealloc_multi_ctl_block_c(ctl_item_c)
!!            use iso_c_binding
!!            type(c_ptr) :: ctl_item_c
!!          end subroutine dealloc_multi_ctl_block_c
!!          subroutine dup_multi_ctl_block_c(ist_org, ist_new, nitem,   &
!!       &                                   org_ptr, new_ptr)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!            type(c_ptr) :: org_ptr, new_ptr
!!          end subroutine dup_multi_ctl_block_c
!!        end interface
!!@endverbatim
      module control_array_updates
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
      subroutine append_control_item_in_array(idx_in, hd_block,         &
     &                                      ctl_item_c, tmp_item_c,     &
     &                                      num_control_array_c,        &
     &                                      alloc_multi_ctl_block_c,    &
     &                                      dealloc_multi_ctl_block_c,  &
     &                                      init_one_ctl_block_c,       &
     &                                      dup_multi_ctl_block_c)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: ctl_item_c
      type(c_ptr) :: tmp_item_c
!
!
      interface
        function num_control_array_c(ctl_item_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint) :: num_control_array_c
          type(c_ptr) :: ctl_item_c
        end function num_control_array_c
!
        subroutine alloc_multi_ctl_block_c(nitem, ctl_item_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: nitem
          type(c_ptr) :: ctl_item_c
        end subroutine alloc_multi_ctl_block_c
!
        subroutine dealloc_multi_ctl_block_c(ctl_item_c)
          use iso_c_binding
          type(c_ptr) :: ctl_item_c
        end subroutine dealloc_multi_ctl_block_c
!
        subroutine init_one_ctl_block_c(idx, hd_block, ctl_item_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: idx
          character(len=kchara), intent(in) :: hd_block
          type(c_ptr) :: ctl_item_c
        end subroutine init_one_ctl_block_c
!
        subroutine dup_multi_ctl_block_c(ist_org, ist_new, nitem,       &
     &                                   org_ptr, new_ptr)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
          type(c_ptr) :: org_ptr, new_ptr
        end subroutine dup_multi_ctl_block_c
      end interface
!
      integer(kind = kint) :: nitem_org, nitem_new, nitem_rest
!
      if(idx_in .lt. 0) return
      if(idx_in .gt. num_control_array_c(ctl_item_c)) return
!
      nitem_org =  num_control_array_c(ctl_item_c)
      nitem_new =  nitem_org + 1
      nitem_rest = nitem_org - idx_in
      call alloc_multi_ctl_block_c(nitem_org, tmp_item_c)
      call dup_multi_ctl_block_c(izero, izero, nitem_org,               &
     &                           ctl_item_c, tmp_item_c)
!
      call dealloc_multi_ctl_block_c(ctl_item_c)
      call alloc_multi_ctl_block_c(nitem_new, ctl_item_c)
!
      call dup_multi_ctl_block_c(izero, izero, idx_in,                  &
     &                           tmp_item_c, ctl_item_c)
      call init_one_ctl_block_c((idx_in+1), hd_block, ctl_item_c)
      call dup_multi_ctl_block_c(idx_in, (idx_in+1), nitem_rest,        &
     &                           tmp_item_c, ctl_item_c)
      call dealloc_multi_ctl_block_c(tmp_item_c)
!
      end subroutine append_control_item_in_array
!
! -----------------------------------------------------------------------
!
      subroutine delete_control_item_in_array                           &
     &                                (idx_in, ctl_item_c, tmp_item_c,  &
     &                                      num_control_array_c,        &
     &                                      alloc_multi_ctl_block_c,    &
     &                                      dealloc_multi_ctl_block_c,  &
     &                                      dup_multi_ctl_block_c)
!
      integer(kind = kint), intent(in) :: idx_in
      type(c_ptr) :: ctl_item_c
      type(c_ptr) :: tmp_item_c
!
      interface
        function num_control_array_c(ctl_item_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint) :: num_control_array_c
          type(c_ptr) :: ctl_item_c
        end function num_control_array_c
!
        subroutine alloc_multi_ctl_block_c(nitem, ctl_item_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: nitem
          type(c_ptr) :: ctl_item_c
        end subroutine alloc_multi_ctl_block_c
!
        subroutine dealloc_multi_ctl_block_c(ctl_item_c)
          use iso_c_binding
          type(c_ptr) :: ctl_item_c
        end subroutine dealloc_multi_ctl_block_c
!
        subroutine dup_multi_ctl_block_c(ist_org, ist_new, nitem,       &
     &                                   org_ptr, new_ptr)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
          type(c_ptr) :: org_ptr, new_ptr
        end subroutine dup_multi_ctl_block_c
      end interface
!
      integer(kind = kint) :: nitem_org, nitem_new, nitem_rest
!
      if(idx_in .le. 0) return
      if(idx_in .gt. num_control_array_c(ctl_item_c)) return
      if(num_control_array_c(ctl_item_c) .le. 1) return
!
      nitem_org =  num_control_array_c(ctl_item_c)
      nitem_new =  nitem_org - 1
      nitem_rest = nitem_org - idx_in
      call alloc_multi_ctl_block_c(nitem_org, tmp_item_c)
      call dup_multi_ctl_block_c(izero, izero, nitem_org,               &
     &                           ctl_item_c, tmp_item_c)
!
      call dealloc_multi_ctl_block_c(ctl_item_c)
      call alloc_multi_ctl_block_c(nitem_new, ctl_item_c)
!
      call dup_multi_ctl_block_c(izero, izero, (idx_in-1),              &
     &                           tmp_item_c, ctl_item_c)
      call dup_multi_ctl_block_c(idx_in, (idx_in-1), nitem_rest,        &
     &                           tmp_item_c, ctl_item_c)
      call dealloc_multi_ctl_block_c(tmp_item_c)
!
      end subroutine delete_control_item_in_array
!
! -----------------------------------------------------------------------
!
      end module control_array_updates
