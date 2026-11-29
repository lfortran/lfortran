module lbound_parameter_01_m
implicit none
integer, parameter :: mp(-2:0, 5:6) = reshape([1, 2, 3, 4, 5, 6], [3, 2])
end module

program lbound_parameter_01
! lbound and ubound without dim of named constant arrays (#17242, #15102)
use lbound_parameter_01_m, only: mp
implicit none
real, parameter :: grid(0:1, -1:1) = reshape([1., 2., 3., 4., 5., 6.], [2, 3])
integer, parameter :: row(10:12) = [7, 8, 9]
integer, parameter :: c3(0:1, 2:3, -1:0) = reshape([1, 2, 3, 4, 5, 6, 7, 8], [2, 2, 2])
integer, parameter :: b(0:*) = [1, 2, 3]
integer, parameter :: a(2:*, 3:*) = reshape([1, 2, 3, 4], [2, 2])
integer, parameter :: z(2:3, 7:6) = reshape([integer ::], [2, 0])
integer, parameter :: lo_g(2) = lbound(grid)
integer, parameter :: hi_g(2) = ubound(grid)
integer :: lo(2), hi(2)
integer(8) :: l8(2)
integer :: decl(sum(ubound(grid)))
integer :: lo3(3), hi3(3)

lo = lbound(grid)
hi = ubound(grid)
if (any(lo /= [0, -1])) error stop 1
if (any(hi /= [1, 1])) error stop 2
if (any(lbound(row) /= 10)) error stop 3
if (any(ubound(row) /= 12)) error stop 4

lo3 = lbound(c3)
hi3 = ubound(c3)
if (any(lo3 /= [0, 2, -1])) error stop 5
if (any(hi3 /= [1, 3, 0])) error stop 6

if (any(lbound(b) /= 0) .or. any(ubound(b) /= 2)) error stop 7
lo = lbound(a)
hi = ubound(a)
if (any(lo /= [2, 3]) .or. any(hi /= [3, 4])) error stop 8
if (a(3, 4) /= 4 .or. b(0) /= 1) error stop 9

lo = lbound(z)
hi = ubound(z)
if (any(lo /= [2, 1]) .or. any(hi /= [3, 0])) error stop 10

lo = lbound(mp)
hi = ubound(mp)
if (any(lo /= [-2, 5]) .or. any(hi /= [0, 6])) error stop 11

if (any(lo_g /= [0, -1]) .or. any(hi_g /= [1, 1])) error stop 12

l8 = lbound(grid, kind=8)
if (any(l8 /= [0_8, -1_8])) error stop 13
if (kind(ubound(grid, kind=8)) /= 8) error stop 14

if (sum(lbound(grid)) /= -1) error stop 15
lo = lbound(grid) * 2
if (any(lo /= [0, -2])) error stop 16
if (size(decl) /= 2) error stop 17
if (size(lbound(c3)) /= 3) error stop 18

if (any(lbound(grid) /= [lbound(grid, 1), lbound(grid, 2)])) error stop 19

print *, lbound(grid), ubound(grid), lbound(row), lo_g, hi_g
end program
