! The imaginary part of real - z is 0 - aimag(z), and that of real + z is
! 0 + aimag(z), which are +0 if aimag(z) is +0 and -0
program complex_real_signed_zero_01
implicit none
real(4) :: x4
real(8) :: x8, w
complex(4) :: z4, q4
complex(8) :: z8, q8, c, za(2), qa(2)
integer :: i
x4 = 0.5
x8 = 0.5d0
z4 = (1.0, 0.0)
z8 = (1.0d0, 0.0d0)
i = 0

q4 = x4 - z4
if (real(q4) /= -0.5 .or. sign(1.0, aimag(q4)) /= 1.0) error stop 1
q8 = x8 - z8
if (real(q8) /= -0.5d0 .or. sign(1.0d0, aimag(q8)) /= 1.0d0) error stop 2
q8 = i - z8
if (real(q8) /= -1 .or. sign(1.0d0, aimag(q8)) /= 1.0d0) error stop 3

! The branch cut of the square root
q8 = sqrt(x8 - z8)
if (abs(q8 - (0.0d0, 1.0d0) * sqrt(0.5d0)) > 1d-14) error stop 4
w = 1.5d6
c = (1500.0d0, 0.0d0)
q8 = sqrt(x8 - w / c**2)
if (aimag(q8) <= 0) error stop 5

! Arrays
za = z8
qa = x8 - za
if (any(sign(1.0d0, aimag(qa)) /= 1.0d0)) error stop 6

! A nonzero imaginary part, and a negative zero
z8 = (1.0d0, 2.0d0)
q8 = x8 - z8
if (q8 /= (-0.5d0, -2.0d0)) error stop 7
z8 = conjg((1.0d0, 0.0d0) * x8 / x8)
q8 = x8 - z8
if (sign(1.0d0, aimag(q8)) /= 1.0d0) error stop 8

q8 = x8 + z8
if (sign(1.0d0, aimag(q8)) /= 1.0d0) error stop 10
q8 = z8 + x8
if (sign(1.0d0, aimag(q8)) /= 1.0d0) error stop 11
q8 = z8 - x8
if (sign(1.0d0, aimag(q8)) /= -1.0d0) error stop 12

! The unary minus does change the sign of a zero
z8 = c
q8 = -z8
if (sign(1.0d0, aimag(q8)) /= -1.0d0) error stop 9
! ... and so does conjg
q8 = conjg(z8)
if (sign(1.0d0, aimag(q8)) /= -1.0d0) error stop 13
if (sign(1.0d0, aimag(conjg(q8))) /= 1.0d0) error stop 14
z4 = (2.0, 3.0)
if (conjg(z4) /= (2.0, -3.0)) error stop 15
print *, "ok"
end program
