program abs_07
! The absolute value of a negative zero is a positive zero, also if the
! argument contains a function reference.
implicit none
integer, parameter :: sp = kind(1.0), dp = kind(1.0d0)
real(sp), parameter :: c4(2) = abs([-0._sp, -3._sp])
real(dp), parameter :: c8(2) = abs([-0._dp, -3._dp])
real(sp) :: a, u(3)
real(dp) :: b, v(3), w(3)
character(5) :: s

a = -7
b = -7
v = [-7, 7, -2]

if (sign(1._sp, quotient_sp(0._sp, a)) > 0) error stop 1
if (sign(1._dp, quotient_dp(0._dp, b)) > 0) error stop 2

if (sign(1._sp, abs(quotient_sp(0._sp, a))) < 0) error stop 3
if (sign(1._dp, abs(quotient_dp(0._dp, b))) < 0) error stop 4
if (sign(1._dp, abs(2*quotient_dp(0._dp, b))) < 0) error stop 5

w = abs(quotient_dp(0._dp, v))
if (any(sign(1._dp, w) < 0)) error stop 6

write (s, "(f5.2)") abs(quotient_dp(0._dp, b))
if (s /= " 0.00") error stop 7

! Other values
if (abs(quotient_sp(14._sp, a)) /= 2) error stop 8
if (abs(quotient_dp(-14._dp, b)) /= 2) error stop 9
w = abs(quotient_dp(14._dp, v))
if (any(w /= [2, 2, 7])) error stop 10
u = abs(quotient_sp([-0._sp, 0._sp, -14._sp], [7._sp, -7._sp, 7._sp]))
if (any(sign(1._sp, u) < 0)) error stop 11
if (any(u /= [0, 0, 2])) error stop 12

! Constant expressions
if (any(sign(1._sp, c4) < 0) .or. any(c4 /= [0, 3])) error stop 13
if (any(sign(1._dp, c8) < 0) .or. any(c8 /= [0, 3])) error stop 14
print *, abs(quotient_sp(0._sp, a)), w

contains

elemental real(sp) function quotient_sp(x, y) result(r)
real(sp), intent(in) :: x, y
r = x/y
end function

elemental real(dp) function quotient_dp(x, y) result(r)
real(dp), intent(in) :: x, y
r = x/y
end function

end program
