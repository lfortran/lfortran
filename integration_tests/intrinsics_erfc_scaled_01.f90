program intrinsics_erfc_scaled_01
! erfc_scaled(x) = exp(x**2)*erfc(x) stays finite for large x, where exp(x**2)
! overflows and erfc(x) underflows. The reference values have 17 digits and
! were computed with mpmath.
use iso_fortran_env, only: int32, int64, sp => real32, dp => real64
implicit none
integer, parameter :: n = 19
real(dp), parameter :: x(n) = [-26.5_dp, -9.25_dp, -5.0_dp, -0.75_dp, 0.0_dp, &
    1e-20_dp, 0.5_dp, 1.0_dp, 3.5_dp, 9.75_dp, 10.0_dp, 10.25_dp, 26.5_dp, &
    27.0_dp, 30.0_dp, 100.0_dp, 1e4_dp, 1e30_dp, 1e300_dp]
real(dp), parameter :: r(n) = [1.9245531624185688e305_dp, &
    2.8863673518085382e37_dp, 144009798674.66104_dp, 3.0031716636274523_dp, &
    1.0_dp, 1.0_dp, 0.61569034419292587_dp, 0.42758357615580700_dp, &
    0.15529365560889430_dp, 0.057565923364815467_dp, 0.056140992743822586_dp, &
    0.054784586952954528_dp, 0.021275046685371106_dp, 0.020881607990420941_dp, &
    0.018795888861416751_dp, 0.0056416137829894329_dp, &
    5.6418958072680841e-5_dp, 5.6418958354775629e-31_dp, &
    5.6418958354775629e-301_dp]
real(dp), parameter :: c(n) = erfc_scaled(x)
real(sp), parameter :: c4(4) = erfc_scaled([-9.25_sp, 1.0_sp, 10.0_sp, 1e30_sp])
real(dp), parameter :: tol = 10*epsilon(1.0_dp)
real(sp), parameter :: tol4 = 5*epsilon(1.0_sp)
real(dp) :: y(n), z
real(sp) :: y4(n - 2), z4
integer :: i
! bit patterns, as comparisons with NaN and infinity can fail with fast-math
integer(int64), parameter :: inf = int(z'7FF0000000000000', int64)
integer(int64), parameter :: nan = int(z'7FF8000000000000', int64)
integer(int32), parameter :: inf4 = int(z'7F800000', int32)
integer(int32), parameter :: nan4 = int(z'7FC00000', int32)

! constant expressions
if (any(abs(c - r) > tol*r)) error stop 1
if (any(abs(c4 - real(r([2, 8, 11, 18]), sp)) > tol4*c4)) error stop 2

! variables: elemental with an array and with scalars
y = x
y = erfc_scaled(y)
print *, y
if (any(abs(y - r) > tol*r)) error stop 3
do i = 1, n
    z = x(i)
    z = erfc_scaled(z)
    if (abs(z - r(i)) > tol*r(i)) error stop 4
end do

! real(4), without the arguments that overflow
y4 = real([x(2:n-1)], sp)
y4 = erfc_scaled(y4)
print *, y4
if (any(abs(y4 - real(r(2:n-1), sp)) > tol4*y4)) error stop 5
z4 = 10
z4 = erfc_scaled(z4)
if (abs(z4 - 0.0561409927_sp) > tol4*z4) error stop 6

! the largest arguments; the results are 1/(x*sqrt(pi))
z = erfc_scaled(huge(z)/4)
if (abs(z*(huge(z)/4) - 0.56418958354775629_dp) > tol) error stop 7
z4 = erfc_scaled(huge(z4)/4)
if (abs(z4*(huge(z4)/4) - 0.564189584_sp) > tol4) error stop 8

! overflow, infinity and NaN
z = -27
if (transfer(erfc_scaled(z), inf) /= inf) error stop 9
z = -1e200_dp
if (transfer(erfc_scaled(z), inf) /= inf) error stop 10
z = transfer(inf, z)
if (transfer(erfc_scaled(z), inf) /= 0) error stop 11
z = transfer(nan, z)
if (.not. is_nan(transfer(erfc_scaled(z), nan))) error stop 12
z4 = -10
if (transfer(erfc_scaled(z4), inf4) /= inf4) error stop 13
z4 = transfer(inf4, z4)
if (transfer(erfc_scaled(z4), inf4) /= 0) error stop 14
z4 = transfer(nan4, z4)
if (iand(transfer(erfc_scaled(z4), nan4), nan4) /= nan4) error stop 15

contains

    logical function is_nan(bits)
    integer(int64), intent(in) :: bits
    is_nan = iand(bits, nan) == nan
    end function

end program
