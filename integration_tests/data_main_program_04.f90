! Initial values of scalars and arrays of the main program, for backends that
! declare the variables with their values (#22123).
program data_main_program_04
implicit none
integer :: n = 5, a(0:2) = 7, i
integer :: b(2, 3), c(4)
integer(8) :: big
logical :: flag, flags(3)
real :: x, y(3)
real(8) :: z(2, 2)
data b /1, 2, 3, 4, 5, 6/, big /-5000000000_8/
data flag /.true./, flags /.false., .true., .false./
data x /-1.5/, y(2) /2.25/, z /4*0.1d0/
c(1) = 9
data (c(i), i = 1, 4) /3, 2*4, -5/
if (n /= 5) error stop 1
if (a(0) /= 7 .or. a(1) /= 7 .or. a(2) /= 7) error stop 2
if (b(2, 1) /= 2 .or. b(1, 2) /= 3 .or. b(2, 3) /= 6) error stop 3
if (big /= -5000000000_8) error stop 4
if (.not. flag .or. flags(1) .or. .not. flags(2) .or. flags(3)) error stop 5
if (abs(x + 1.5) > 1e-6 .or. abs(y(2) - 2.25) > 1e-6) error stop 6
if (abs(z(2, 2) - 0.1d0) > 1d-14 .or. abs(z(1, 2) - 0.1d0) > 1d-14) error stop 7
if (c(1) /= 9 .or. c(2) /= 4 .or. c(3) /= 4 .or. c(4) /= -5) error stop 8
b(1, 2) = b(1, 2) + n
if (b(1, 2) /= 8 .or. b(2, 1) /= 2) error stop 9
end program
