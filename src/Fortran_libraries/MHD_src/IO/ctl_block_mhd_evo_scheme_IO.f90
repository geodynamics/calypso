!>@file   ctl_block_mhd_evo_scheme_IO.f90
!!@brief  module ctl_block_mhd_evo_scheme_IO
!!
!!@author H. Matsui
!!@date Programmed in March, 2004
!
!> @brief Set initial data for spectrum dynamos
!!
!!@verbatim
!!      subroutine read_time_loop_ctl(hd_block, mevo_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(mhd_evo_scheme_control), intent(inout) :: mevo_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_time_loop_ctl(mevo_ctl, level)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(mhd_evo_scheme_control), intent(in) :: mevo_ctl
!!        integer(kind = kint), intent(inout) :: level
!!
!! !!!   method for time evolution  !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!!   iflag_supg_ctl:      0...no SUPG 1...SUPG
!!   iflag_supg_v_ctl           Off
!!   iflag_supg_t_ctl           Off
!!   iflag_supg_b_ctl           Off
!!   iflag_supg_c_ctl           Off
!!
!!   num_multi_pass_ctl:  iteration counts for multi pass
!!   maxiter_ctl:         maximum iteration number for correction
!!   eps_4_velo_ctl:      ||div v||_{n} / ||div v||_{n-1}
!!   eps_4_magne_ctl:     ||div B||_{n} / ||div B||_{n-1}
!!   scheme_ctl:          Scheme for time evolution
!!                 explicit_Euler...explicit_Euler
!!                 2nd_Adams_Bashforth...2nd_Adams_Bashforth
!!                 Crank_Nicolson...Crank_Nicolson with 2nd_Adams_Bashforth
!!                 Crank_Nicolson_consist...Crank_Nicolson
!!                                         with consistent mass matrix
!!   eps_crank_ctl:        
!!   method_4_velo_ctl:    method for Crank Nicolson Scheme
!!   precond_4_crank_ctl:  preconditioning method for Crank Nicolson Scheme
!!
!!   Legendre_trans_loop_ctl: Legendre_transform loop type
!!                   ('inner_radial_loop' 'outer_radial_loop' 'long_loop')
!!   FFT_library_ctl:  Selection of FFT librarry  ('FFTW3' or 'FFTPACK')
!!   import_table_mode_ctl:   Selection of import mode
!!                     ('regular_table' or 'reversed_table')
!!   send_recv_routine_ctl:    Selection of send_recv_routines
!!                     ('SEND_RECV', 'AllToAllv', or 'AllToAll')
!!   Legendre_vector_length_ctl:  vector length for Legendre transform
!!
!! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!!    begin time_loop_ctl
!!      iflag_supg_ctl           0
!!      num_multi_pass_ctl       1
!!      maxiter_ctl              1
!!      eps_4_velo_ctl           5.0e-1
!!      eps_4_magne_ctl          5.0e-1
!!      scheme_ctl              Crank_Nicolson
!!      diffuse_correct_ctl     On
!!      coef_implicit_ctl       5.0e-1
!!      coef_imp_v_ctl          5.0e-1
!!      coef_imp_t_ctl          5.0e-1
!!      coef_imp_b_ctl          5.0e-1
!!      coef_imp_c_ctl          5.0e-1
!!
!!      eps_crank_ctl           1.0e-6
!!      eps_B_solver_ctl        1.0e-6
!!      method_4_velo_ctl      CG 
!!      precond_4_crank_ctl     SSOR   
!!
!!      Legendre_trans_loop_ctl   'inner_radial_loop'
!!      FFT_library_ctl           'FFTW'
!!
!!      Legendre_vector_length_ctl    2
!!    end time_loop_ctl
!!
!! !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
      module ctl_block_mhd_evo_scheme_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_mhd_evo_scheme
!
      implicit  none
!
      private :: read_time_loop_ctl_items_c
      private :: set_MHD_time_evo_ctl_flag_c
      private :: exit_MHD_time_evo_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_time_loop_ctl(hd_block, mevo_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(mhd_evo_scheme_control), intent(inout), target :: mevo_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(mevo_ctl), c_buf,    &
     &                             read_time_loop_ctl_items_c,          &
     &                             set_MHD_time_evo_ctl_flag_c,         &
     &                             exit_MHD_time_evo_ctl_flag_c)
!
      end subroutine read_time_loop_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_time_loop_ctl(mevo_ctl, c_buf)
!
      use skip_comment_f
      use ctl_data_mhd_evo_scheme_IO
      use write_control_elements
!
      type(mhd_evo_scheme_control), intent(in) :: mevo_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(mevo_ctl%flag_MHD_time_evo_ctl .eqv. .FALSE.) return
!
      maxlen = max_label_len_time_loop_ctl(izero)
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       mevo_ctl%block_name)
      call write_time_loop_ctl_items(maxlen, mevo_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      mevo_ctl%block_name)
!
      end subroutine write_time_loop_ctl
!
!   --------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_MHD_time_evo_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(mhd_evo_scheme_control), pointer :: mevo_ctl
!
      call c_f_pointer(blk_ptr, mevo_ctl)
      mevo_ctl%flag_MHD_time_evo_ctl = flag
!
      end subroutine set_MHD_time_evo_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_MHD_time_evo_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(mhd_evo_scheme_control), pointer :: mevo_ctl
!
      call c_f_pointer(blk_ptr, mevo_ctl)
      exit_MHD_time_evo_ctl_flag_c = mevo_ctl%flag_MHD_time_evo_ctl
!
      end function exit_MHD_time_evo_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_time_loop_ctl_items_c(blk_ptr, c_buf)
!
      use ctl_data_mhd_evo_scheme_IO
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(mhd_evo_scheme_control), pointer :: mevo_ctl
!
      call c_f_pointer(blk_ptr, mevo_ctl)
      call read_time_loop_ctl_items(mevo_ctl, c_buf)
!
      end subroutine read_time_loop_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_mhd_evo_scheme_IO
