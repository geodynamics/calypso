!> @file  t_zonal_drift_extern_magne.f90
!!      module t_zonal_drift_extern_magne
!!
!! @author  H. Matsui
!! @date Programmed in June, 2013
!
!> @brief Structure for drifting zonal magnetic field
!!
!!@verbatim
!!      subroutine load_init_evoleved_extern_B(cd_prop, exten_field)
!!      subroutine set_zonal_drift_extern_B(time, sph_rj, ipol_base,    &
!!     &                                   cd_prop, exten_field, rj_fld)
!!      subroutine dealloc_given_external_field(cd_prop, exten_field)
!!        real(kind = kreal), intent(in) :: time
!!        type(sph_rj_grid), intent(in) :: sph_rj
!!        type(base_field_address), intent(in) :: ipol_base
!!        type(conductive_property), intent(in) :: cd_prop
!!        type(given_external_field), intent(inout) :: exten_field
!!        type(phys_data), intent(inout) :: rj_fld
!!@endverbatim
!!
      module t_zonal_drift_extern_magne
!
      use m_precision
!
      use t_field_labels
      use t_radial_field_data
      use t_physical_property
!
      implicit none
!
      type given_external_field
        type(radial_field_data) :: extern_B
!
        type(radial_field_data) :: evo_extern_B
        type(radial_field_data) :: evo_dBdt
      end type given_external_field
!
      private :: init_evolved_extern_B
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine load_init_evoleved_extern_B(cd_prop, exten_field)
!
      use calypso_mpi
      use bcast_radial_field
      use m_base_field_labels
      use load_external_B_from_file
!
      type(conductive_property), intent(in) :: cd_prop
!
      type(given_external_field), intent(inout) :: exten_field
!
      integer, parameter :: irank_load = 0
!
      if(my_rank .eq. irank_load) then
        call s_load_extern_B_from_file(cd_prop%ext_magne_file_name,     &
     &                              background_B, exten_field%extern_B)
      end if
      call s_bcast_radial_field(irank_load, exten_field%extern_B)
      call init_evolved_extern_B(cd_prop%omega_external_B,              &
     &    exten_field%extern_B, exten_field%evo_extern_B,               &
     &    exten_field%evo_dBdt)
!
      end subroutine load_init_evoleved_extern_B
!
! -------------------------------------------------------------------
!
      subroutine set_zonal_drift_extern_B(time, sph_rj, ipol_base,      &
     &                                   cd_prop, exten_field, rj_fld)
!
      use t_spheric_rj_data
      use t_phys_data
      use m_base_field_labels
!
      use cal_sph_extern_magnetic_fld
!
      real(kind = kreal), intent(in) :: time
      type(sph_rj_grid), intent(in) :: sph_rj
      type(base_field_address), intent(in) :: ipol_base
      type(conductive_property), intent(in) :: cd_prop
!
      type(given_external_field), intent(inout) :: exten_field
      type(phys_data), intent(inout) :: rj_fld
!
! 
      call cal_evolved_extern_B(time, cd_prop%omega_external_B,         &
     &    exten_field%extern_B, exten_field%evo_extern_B)
      call set_extern_B_to_rj_field(sph_rj, background_B,               &
     &    exten_field%evo_extern_B, rj_fld%n_point,                     &
     &    n_vector, rj_fld%d_fld(1,ipol_base%i_back_B))
!
      if(cd_prop%omega_external_B .eq. zero) return
      call cal_evolved_ext_dBdt(cd_prop%omega_external_B,               &
     &    exten_field%evo_extern_B, exten_field%evo_dBdt)
      call set_extern_B_to_rj_field(sph_rj, change_background_B,        &
     &    exten_field%evo_dBdt, rj_fld%n_point,                         &
     &    n_vector, rj_fld%d_fld(1,ipol_base%i_back_dBdt))
!
      end subroutine set_zonal_drift_extern_B
!
! -------------------------------------------------------------------
!
      subroutine dealloc_given_external_field(cd_prop, exten_field)
!
      type(conductive_property), intent(in) :: cd_prop
      type(given_external_field), intent(inout) :: exten_field
!
!
      call dealloc_radial_field_data(exten_field%extern_B)
      call dealloc_radial_field_name(exten_field%extern_B)
!
      call dealloc_radial_field_data(exten_field%evo_extern_B)
      call dealloc_radial_field_name(exten_field%evo_extern_B)
!
      if(cd_prop%omega_external_B .eq. zero) return
      call dealloc_radial_field_data(exten_field%evo_dBdt)
      call dealloc_radial_field_name(exten_field%evo_dBdt)
!
      end subroutine dealloc_given_external_field
!
! -------------------------------------------------------------------
! -------------------------------------------------------------------
!
      subroutine init_evolved_extern_B(omega, extern_B,                 &
     &                                 evo_extern_B, evo_dBdt)
!
      use m_base_field_labels
!
      real(kind = kreal), intent(in) :: omega
!
      type(radial_field_data), intent(inout) :: extern_B
      type(radial_field_data), intent(inout) :: evo_extern_B
      type(radial_field_data), intent(inout) :: evo_dBdt
!
!
      call copy_radial_field_num(extern_B, evo_extern_B)
      call alloc_radial_field_name(evo_extern_B)
      call copy_radial_field_name(extern_B%nfld_rfld,                   &
     &                            extern_B, evo_extern_B)
      call alloc_radial_field_data(evo_extern_B)
!
      if(omega .eq. zero) return
      call copy_radial_field_num(extern_B, evo_dBdt)
      call alloc_radial_field_name(extern_B)
      call copy_radial_field_name(extern_B%nfld_rfld,                   &
     &                            extern_B, evo_dBdt)
      evo_dBdt%rfld_name(1:evo_dBdt%nfld_rfld)                          &
     &                             = change_background_B%name
      call alloc_radial_field_data(evo_dBdt)
!
      end subroutine init_evolved_extern_B
!
! -------------------------------------------------------------------
!
      end module t_zonal_drift_extern_magne
