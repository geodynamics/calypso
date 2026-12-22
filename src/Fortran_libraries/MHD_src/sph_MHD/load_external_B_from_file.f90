!> @file  load_external_B_from_file.f90
!!      module load_external_B_from_file
!!
!! @author  H. Matsui
!! @date Programmed in June, 2013
!
!> @brief Structure for field data IO
!!
!!@verbatim
!!      subroutine s_load_extern_B_from_file(file_name, field, extern_B)
!!        character(len = kchara), intent(in) :: file_name
!!        type(field_def), intent(in) :: field
!!        type(radial_field_data), intent(inout) :: extern_B
!!@endverbatim
!!
!
      module load_external_B_from_file
!
      use m_precision
!
      use t_field_labels
      use t_radial_field_data
!
      implicit none
!
      private :: count_extern_B_area_from_IO
      private :: set_extern_B_area_from_IO
      private :: set_radial_external_B_from_IO
      private :: duplicate_flag_for_modes
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine s_load_extern_B_from_file(file_name, field, extern_B)
!
      use t_time_data
!
      use radial_field_file_IO
      use cal_minmax_and_stacks
!
      character(len = kchara), intent(in) :: file_name
      type(field_def), intent(in) :: field
!
      type(radial_field_data), intent(inout) :: extern_B
!
      type(time_data) :: t_IO
      type(radial_field_data) :: r_fld_IO
      integer(kind = kint) :: iend
      integer(kind = kint) :: num_modes
!
!
      call read_and_alloc_step_radial_fld(file_name,                    &
     &                                    t_IO, r_fld_IO, iend)
!
      extern_B%nri_rfld =  r_fld_IO%nri_rfld
      num_modes = count_extern_B_area_from_IO(field, r_fld_IO)
!
      call alloc_radial_field_name(num_modes, extern_B)
      extern_B%num_rcomps(1:extern_B%nfld_rfld) = 3
      call s_cal_total_and_stacks(extern_B%nfld_rfld,                   &
     &                            extern_B%num_rcomps, izero,           &
     &                            extern_B%istack_rcomps,               &
     &                            extern_B%ntot_rcomps)
!
      call set_extern_B_area_from_IO(field, r_fld_IO, extern_B)
!
      call alloc_radial_field_data(r_fld_IO%nri_rfld, extern_B)
      call set_radial_external_B_from_IO(r_fld_IO, extern_B)
!
      call dealloc_radial_field_data(r_fld_IO)
      call dealloc_radial_field_name(r_fld_IO)
!
      end subroutine s_load_extern_B_from_file
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      integer(kind = kint) function                                     &
     &      count_extern_B_area_from_IO(field, r_fld_IO)
!
      use skip_comment_f
!
      type(field_def), intent(in) :: field
      type(radial_field_data), intent(in) :: r_fld_IO
      integer(kind = kint) :: icou
!
      integer(kind = kint) :: lm1
!
      icou = 0
      do lm1 = 1, r_fld_IO%nfld_rfld
        if(cmp_no_case(r_fld_IO%rfld_name(lm1),                         &
     &                 field%name)  .eqv. .FALSE.) cycle
        icou = icou + duplicate_flag_for_modes(lm1, field, r_fld_IO)
      end do
      count_extern_B_area_from_IO = 2 * icou
!
      end function count_extern_B_area_from_IO
!
! -------------------------------------------------------------------
!
      subroutine set_extern_B_area_from_IO(field, r_fld_IO, extern_B)
!
      use t_field_labels
      use skip_comment_f
!
      type(field_def), intent(in) :: field
      type(radial_field_data), intent(in) :: r_fld_IO
      type(radial_field_data), intent(inout) :: extern_B
!
      integer(kind = kint) :: icou, lm1
!
      icou = 0
      do lm1 = 1, r_fld_IO%nfld_rfld
        if(cmp_no_case(r_fld_IO%rfld_name(lm1),                         &
     &                 field%name) .eqv. .FALSE.) cycle
!
        if(duplicate_flag_for_modes(lm1, field, r_fld_IO) .gt. 0) then
          icou = icou + 1
!
          extern_B%rfld_name(2*icou-1) =   field%name
          extern_B%rfld_name(2*icou  ) =   field%name
          extern_B%l_rfld(2*icou-1) =      r_fld_IO%l_rfld(lm1)
          extern_B%l_rfld(2*icou  ) =      r_fld_IO%l_rfld(lm1)
          extern_B%m_rfld(2*icou-1) =  abs(r_fld_IO%m_rfld(lm1))
          extern_B%m_rfld(2*icou  ) = -abs(r_fld_IO%m_rfld(lm1))
        end if
      end do
!
      end subroutine set_extern_B_area_from_IO
!
! -------------------------------------------------------------------
!
      subroutine set_radial_external_B_from_IO(r_fld_IO, extern_B)
!
      type(radial_field_data), intent(in) :: r_fld_IO
      type(radial_field_data), intent(inout) :: extern_B
!
      integer(kind = kint) :: lm1, lm2, ist1, ist2, k
!
!
      do lm1 = 1, extern_B%nfld_rfld
        do lm2 = 1, r_fld_IO%nfld_rfld
          if(extern_B%l_rfld(lm1) .ne. r_fld_IO%l_rfld(lm2)) cycle
          if(extern_B%m_rfld(lm1) .eq. r_fld_IO%m_rfld(lm2)) then
            ist1 = extern_B%istack_rcomps(lm1-1)
            ist2 = r_fld_IO%istack_rcomps(lm2-1)
            do k = 1, r_fld_IO%nri_rfld
              extern_B%r_fld(k,ist1+1) = r_fld_IO%r_fld(k,ist2+1)
              extern_B%r_fld(k,ist1+2) = r_fld_IO%r_fld(k,ist2+3)
              extern_B%r_fld(k,ist1+3) = r_fld_IO%r_fld(k,ist2+2)
            end do
            exit
          end if
        end do
      end do
!
      end subroutine set_radial_external_B_from_IO
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      integer(kind = kint) function                                     &
     &              duplicate_flag_for_modes(lm1, field, r_fld_IO)
!
      use t_field_labels
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: lm1
      type(field_def), intent(in) :: field
      type(radial_field_data), intent(in) :: r_fld_IO
      integer(kind = kint) :: iflag_dup
!
      integer(kind = kint) :: lm2
!
!
      iflag_dup = 1
      do lm2 = lm1+1, r_fld_IO%nfld_rfld
        if(cmp_no_case(r_fld_IO%rfld_name(lm2),                         &
     &                 field%name) .eqv. .FALSE.) cycle
        if(r_fld_IO%l_rfld(lm1) .ne. r_fld_IO%l_rfld(lm2)) cycle
        if(abs(r_fld_IO%m_rfld(lm1))                                    &
     &            .eq. abs(r_fld_IO%m_rfld(lm2))) iflag_dup = 0
      end do
      duplicate_flag_for_modes =  iflag_dup
!
      end function duplicate_flag_for_modes
!
! -------------------------------------------------------------------
!
      end module load_external_B_from_file
