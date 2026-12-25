program parameter_42
! A unary operator applied to a named constant array is a constant expression
! for every intrinsic type and kind.
use iso_fortran_env, only: int8, int16, int64, dp => real64
implicit none
complex, parameter :: z(2) = [(1.0, 2.0), (3.0, -4.0)]
complex, parameter :: mz(2) = -z
complex(dp), parameter :: w(2, 2) = reshape([(1.5_dp, 0.0_dp), &
    (0.0_dp, -2.5_dp), (4.0_dp, 8.0_dp), (-0.5_dp, 0.25_dp)], [2, 2])
complex(dp), parameter :: stacked(2, 2, 2) = reshape([w, -w], [2, 2, 2])
logical, parameter :: l(3) = [.true., .false., .true.]
logical, parameter :: nl(3) = .not. l
logical, parameter :: nl2(0:1, 2) = .not. reshape([l, .false.], [2, 2])
integer(int8), parameter :: b(3) = [1_int8, -2_int8, 127_int8]
integer(int8), parameter :: mb(3) = -b
integer(int16), parameter :: s(2) = -[300_int16, -301_int16]
integer(int64), parameter :: k(2) = -[5000000000_int64, -1_int64]
! Constant expressions are also needed for array bounds and kinds
integer :: a(count(.not. l)), c(int(-real(mz(1))))
integer :: i, j

if (any(mz /= [(-1.0, -2.0), (-3.0, 4.0)])) error stop 1
if (any(stacked(:, :, 1) /= w)) error stop 2
do j = 1, 2
    do i = 1, 2
        if (real(stacked(i, j, 2)) /= -real(w(i, j))) error stop 3
        if (aimag(stacked(i, j, 2)) /= -aimag(w(i, j))) error stop 4
    end do
end do
if (nl(1) .or. .not. nl(2) .or. nl(3)) error stop 5
if (nl2(0, 1) .or. .not. nl2(1, 1)) error stop 6
if (nl2(0, 2) .or. .not. nl2(1, 2)) error stop 7
if (any(mb /= [-1_int8, 2_int8, -127_int8])) error stop 8
if (s(1) /= -300 .or. s(2) /= 301) error stop 9
if (k(1) /= -5000000000_int64 .or. k(2) /= 1) error stop 10
if (size(a) /= 1 .or. size(c) /= 1) error stop 11
if (merge(1, 2, nl(2)) /= 1) error stop 12
end program
