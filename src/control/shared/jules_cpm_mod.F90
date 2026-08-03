! *****************************COPYRIGHT*******************************
! (C) Crown copyright Met Office. All rights reserved.
! For further details please refer to the file COPYRIGHT.txt
! which you should have received as part of this distribution.
! *****************************COPYRIGHT*******************************

module jules_cpm_mod

use um_types,                     only: real_jlslsm
use water_constants_mod,          only: hcapv, hcapw, hcapi
use planet_constants_mod,         only: cpd => cp

implicit none

public :: cpv_cpm, cl_cpm, ci_cpm
public :: set_jules_cp_coeffs

real(kind=real_jlslsm) :: cpv_cpm = 0.0_real_jlslsm
real(kind=real_jlslsm) :: cl_cpm  = 0.0_real_jlslsm
real(kind=real_jlslsm) :: ci_cpm  = 0.0_real_jlslsm

contains

! Set the heat capacity coefficients based on the jules_cp value
subroutine set_jules_cp_coeffs(jules_mode, jules_cp_none, jules_cp_dry, jules_cp_moist)

integer, intent(in) :: jules_mode       ! Input namelist option
integer, intent(in) :: jules_cp_none    ! Enumerator for "none" option
integer, intent(in) :: jules_cp_dry     ! Enumerator for "dry" option
integer, intent(in) :: jules_cp_moist   ! Enumerator for "moist" option

if (jules_mode == jules_cp_none) then
  cpv_cpm = 0.0_real_jlslsm
  cl_cpm  = 0.0_real_jlslsm
  ci_cpm  = 0.0_real_jlslsm
else if (jules_mode == jules_cp_dry) then
  cpv_cpm = cpd
  cl_cpm  = cpd
  ci_cpm  = cpd
else if (jules_mode == jules_cp_moist) then
    cpv_cpm = hcapv
    cl_cpm  = hcapw
    ci_cpm  = hcapi
end if

end subroutine set_jules_cp_coeffs

end module jules_cpm_mod