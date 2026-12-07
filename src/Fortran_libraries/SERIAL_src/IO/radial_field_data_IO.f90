!>@file  radial_field_data_IO.f90
!!       module radial_field_data_IO
!!
!!@author H. Matsui
!!@date   Programmed 2007
!!@date   modified in May, 2015
!
!> @brief Data IO rountines for field data IO
!!
!!@verbatim
!!      subroutine write_radial_field_data                              &
!!     &         (id_file, nnod64, num_field, ntot_comp, ncomp_field,   &
!!     &          field_name, l_field_degree, m_field_order, field_data)
!!        integer(kind = kint), intent(in) :: id_file
!!        integer(kind = kint_gl), intent(in) :: nnod64
!!        integer(kind = kint), intent(in) :: num_field
!!        integer(kind = kint), intent(in) :: ntot_comp
!!        integer(kind = kint), intent(in) :: ncomp_field(num_field)
!!        character(len=kchara), intent(in) :: field_name(num_field)
!!        real(kind = kreal), intent(in) :: field_data(nnod64, ntot_comp)
!!      subroutine read_radial_field_data                               &
!!     &         (id_file, nnod64, num_field, ntot_comp, ncomp_field,   &
!!     &          field_name, l_field_degree, m_field_order,            &
!!     &          field_data, iend)
!!      subroutine read_radial_field_name                               &
!!     &         (id_file, nnod64, num_field, ncomp_field,              &
!!     &          field_name, l_field_degree, m_field_order, iend)
!!        integer(kind = kint), intent(in) :: id_file
!!        integer(kind = kint_gl), intent(in) :: nnod64
!!        integer(kind = kint), intent(in) :: num_field
!!        integer(kind = kint), intent(in) :: ncomp_field(num_field)
!!        character(len=kchara), intent(inout) :: field_name(num_field)
!!        real(kind = kreal), intent(inout)                             &
!!       &                   :: field_data(nnod64, ntot_comp)
!!        integer(kind = kint), intent(inout) :: iend
!!@endverbatim
!
      module radial_field_data_IO
!
      use m_precision
!
      implicit none
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine write_radial_field_data                                &
     &         (id_file, nnod64, num_field, ntot_comp, ncomp_field,     &
     &          field_name, l_field_degree, m_field_order, field_data)
!
      use field_data_IO
!
      integer(kind = kint), intent(in) :: id_file
!
      integer(kind = kint_gl), intent(in) :: nnod64
      integer(kind = kint), intent(in) :: num_field
      integer(kind = kint), intent(in) :: ntot_comp
      integer(kind = kint), intent(in) :: ncomp_field(num_field)
      character(len=kchara), intent(in) :: field_name(num_field)
      integer(kind = kint), intent(in) :: l_field_degree(num_field)
      integer(kind = kint), intent(in) :: m_field_order(num_field)
      real(kind = kreal), intent(in) :: field_data(nnod64, ntot_comp)
!
      integer(kind = kint_gl) :: inod
      integer(kind = kint) :: i_fld, icou, ist
      character(len=kchara) :: fmt_txt
!
!
      call write_field_head(id_file, nnod64, num_field, ncomp_field)
!
      icou = 0
      do i_fld = 1, num_field
        write(id_file,'(a, a4, 2i16)') trim(field_name(i_fld)), '    ', &
     &                                l_field_degree(i_fld),            &
     &                                m_field_order(i_fld)
!
        ist = icou + 1
        icou = icou + ncomp_field(i_fld)
        write(fmt_txt,'(a1,i1,a16)')                                    &
     &                   '(', ncomp_field(i_fld), '(1pE28.18e3),a1)'
        do inod = 1, nnod64
          write(id_file,fmt_txt) field_data(inod,ist:icou)
        end do
      end do
!
      end subroutine write_radial_field_data
!
! -------------------------------------------------------------------
!
      subroutine read_radial_field_data                                 &
     &         (id_file, nnod64, num_field, ntot_comp, ncomp_field,     &
     &          field_name, l_field_degree, m_field_order,              &
     &          field_data, iend)
!
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_file
!
      integer(kind = kint_gl), intent(in) :: nnod64
      integer(kind = kint), intent(in) :: num_field
      integer(kind = kint), intent(in) :: ntot_comp
      integer(kind = kint), intent(in) :: ncomp_field(num_field)
!
      character(len=kchara), intent(inout) :: field_name(num_field)
      integer(kind = kint), intent(inout) :: l_field_degree(num_field)
      integer(kind = kint), intent(inout) :: m_field_order(num_field)
      real(kind = kreal), intent(inout)                                 &
     &                   :: field_data(nnod64, ntot_comp)
      integer(kind = kint), intent(inout) :: iend
!
      character(len=255) :: character_4_read
      integer(kind = kint_gl) :: inod
      integer(kind = kint) :: i_fld, icou, ist
!
!
      icou = 0
      do i_fld = 1, num_field
        call skip_comment(id_file, character_4_read, iend)
        if(iend .gt. 0) return
        read(character_4_read,*) field_name(i_fld),                     &
     &                          l_field_degree(i_fld),                  &
     &                          m_field_order(i_fld)
!
        ist = icou + 1
        icou = icou + ncomp_field(i_fld)
        do inod = 1, nnod64
          read(id_file,*)  field_data(inod,ist:icou)
        end do
      end do
!
      end subroutine read_radial_field_data
!
! -------------------------------------------------------------------
!
      subroutine read_radial_field_name                                 &
     &         (id_file, nnod64, num_field, ncomp_field,                &
     &          field_name, l_field_degree, m_field_order, iend)
!
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_file
!
      integer(kind = kint_gl), intent(in) :: nnod64
      integer(kind = kint), intent(in) :: num_field
      integer(kind = kint), intent(in) :: ncomp_field(num_field)
!
      character(len=kchara), intent(inout) :: field_name(num_field)
      integer(kind = kint), intent(inout) :: l_field_degree(num_field)
      integer(kind = kint), intent(inout) :: m_field_order(num_field)
      integer(kind = kint), intent(inout) :: iend
!
      character(len=255) :: character_4_read
      integer(kind = kint_gl) :: inod
      integer(kind = kint) :: i_fld, icou, ist, i
      real(kind = kreal) :: rtmp
!
!
      icou = 0
      do i_fld = 1, num_field
        call skip_comment(id_file, character_4_read, iend)
        if(iend .gt. 0) return
        read(character_4_read,*) field_name(i_fld),                     &
     &                          l_field_degree(i_fld),                  &
     &                          m_field_order(i_fld)
!
        ist = icou + 1
        icou = icou + ncomp_field(i_fld)
        do inod = 1, nnod64
          read(id_file,*) (rtmp,i=ist,icou)
        end do
      end do
!
      end subroutine read_radial_field_name
!
! -------------------------------------------------------------------
!
      end module radial_field_data_IO
