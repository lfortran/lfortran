program real4_constant_fold_01
! A real(4) or complex(4) constant expression evaluated by the compiler has the
! value rounded to real(4), so converting it to real(8) adds no digits.
implicit none
real(4), parameter :: p = log(1.1921e-07)
complex(4), parameter :: z = sqrt((1.1, 0.3))
real(4), parameter :: a(2) = log([3.0, 5.0])
real(4) :: x, b(2) = 0.1d0
complex(4) :: c = 0.1d0
integer(8) :: i

x = 1.1921e-07
if (abs(real(log(1.1921e-07), 8) - real(log(x), 8)) > 1d-6) error stop
call check(real(p, 8), -15.9423790)
call check(p * 1d0, -15.9423790)
call check(real(real(z), 8), 1.05834198)
call check(real(aimag(z), 8), 0.141731128)
call check(real(a(1), 8), 1.09861231)
call check(real(b(2), 8), 0.1)
call check(real(real(c), 8), 0.1)

call check(real(log(1.1921e-07), 8), -1.59423790E+01)
call check(real(sqrt(2.0), 8), 1.41421354)
call check(real(exp(0.7), 8), 2.01375270)
call check(real(sin(0.7), 8), 6.44217670E-01)
call check(real(acos(0.3), 8), 1.26610363)
call check(real(tanh(0.7), 8), 6.04367793E-01)
call check(real(log10(3.0), 8), 4.77121264E-01)
call check(real(gamma(3.3), 8), 2.68343735)
call check(real(log_gamma(3.3), 8), 9.87098515E-01)
call check(real(erf(0.7), 8), 6.77801192E-01)
call check(real(erfc(0.7), 8), 3.22198808E-01)
call check(real(erfc_scaled(0.7), 8), 5.25930345E-01)
call check(real(bessel_j0(1.3), 8), 6.20086014E-01)
call check(real(bessel_yn(2, 1.3), 8), -1.13041186)
call check(real(atan2(1.0, 3.0), 8), 3.21750551E-01)
call check(real(asind(0.3), 8), 1.74576035E+01)
call check(real(dim(8.3, 0.1), 8), 8.19999981)
call check(real(max(log(3.0), 0.5), 8), 1.09861231)
call check(real(-log(3.0), 8), -1.09861231)
call check(real(sin(log(3.0)*3.1) + sqrt(3.0), 8), 1.47100496)
call check(real(0.3**5, 8), 2.43000058E-03)
call check(real(real(0.1d0), 8), 1.00000001E-01)
call check(real(real(9007199791611905_8), 8), 9.00720033E+15)
call check(real(real(log((1.1, 0.3))), 8), 1.31182149E-01)
call check(real(aimag(log((1.1, 0.3))), 8), 2.66252041E-01)
call check(real(abs((1.1, 0.3)), 8), 1.14017546)
call check(real(sum([log(3.0), sqrt(3.0)]), 8), 2.83066320)
call check(real(maxval(log([3.0, 5.0])), 8), 1.60943794)
call check(real(real(log((1.1, 0.3))), 8), 1.31182149E-01)
call check(real(aimag(log((1.1, 0.3))), 8), 2.66252041E-01)
call check(real(real(sqrt((1.1, 0.3))), 8), 1.05834198)
call check(real(aimag(sqrt((1.1, 0.3))), 8), 1.41731128E-01)
call check(real(real(exp((1.1, 0.3))), 8), 2.86998940)
call check(real(aimag(exp((1.1, 0.3))), 8), 8.87791812E-01)
call check(real(real((1.1, 0.3)*(0.7, 1.9)), 8), 1.99999988E-01)
call check(real(aimag((1.1, 0.3)*(0.7, 1.9)), 8), 2.29999995)
call check(real(real((1.1, 0.3)/(0.7, 1.9)), 8), 3.26829284E-01)
call check(real(aimag((1.1, 0.3)/(0.7, 1.9)), 8), -4.58536595E-01)
call check(real(real((1.1, 0.3)**(0.7, 1.9)), 8), 5.99237621E-01)
call check(real(aimag((1.1, 0.3)**(0.7, 1.9)), 8), 2.78911471E-01)
call check(real(real(cmplx(0.1d0, 0.3d0)), 8), 1.00000001E-01)
call check(real(aimag(cmplx(0.1d0, 0.3d0)), 8), 3.00000012E-01)
call check(real(real(cmplx(9007199791611905_8, 0)), 8), 9.00720033E+15)
call check(real(aimag(cmplx(9007199791611905_8, 0)), 8), 0.00000000)
call check(real(real(-log((1.1, 0.3))), 8), -1.31182149E-01)
call check(real(aimag(-log((1.1, 0.3))), 8), -2.66252041E-01)

! The conversion of a 64-bit integer rounds once, as at run time
i = 9007199791611905_8
if (real(9007199791611905_8) /= real(i)) error stop
if (cmplx(9007199791611905_8, 0) /= cmplx(i, 0)) error stop
print *, "ok"

contains

subroutine check(x, expected)
real(8), intent(in) :: x
real(4), intent(in) :: expected
if (x /= real(expected, 8)) then
    print *, x, expected
    error stop
end if
end subroutine

end program
