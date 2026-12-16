program lbound_parameter_02
! lbound and ubound of named constant arrays with a dim that is not constant (#17242)
implicit none
real, parameter :: grid(0:1, -1:1) = reshape([1., 2., 3., 4., 5., 6.], [2, 3])
integer, parameter :: row(10:12) = [7, 8, 9]
integer :: k

k = 2
if (lbound(grid, k) /= -1 .or. ubound(grid, k) /= 1) error stop 1
if (size(grid, k) /= 3) error stop 2
k = 1
if (lbound(grid, k) /= 0 .or. ubound(grid, k) /= 1) error stop 3
if (lbound(row, k) /= 10 .or. ubound(row, k) /= 12) error stop 4
if (lbound(row, k, kind=8) /= 10_8) error stop 5
print *, lbound(grid, k), ubound(row, k)
end program
