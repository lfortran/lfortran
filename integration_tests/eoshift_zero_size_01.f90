program eoshift_zero_size_01
implicit none
integer :: e(0), b(0), z(0, 3), r(0, 3), a(4), m(2, 3), s
character(len=5) :: c(0), d(0)
s = 1
b = eoshift(e, 1)
if (size(b) /= 0) error stop 1
b = eoshift(e, -s)
if (size(b) /= 0) error stop 2
d = eoshift(c, 1)
if (size(d) /= 0) error stop 3
call eoshift_zero_size_01_dummy(c)
! gfortran -fcheck=all wrongly stops here: "SHIFT ... should not be zero-sized"
r = eoshift(z, [1, -1, 2], dim=1)
if (size(r) /= 0) error stop 4
! a shift as large as the extent or larger
a = [1, 2, 3, 4]
s = 4
if (any(eoshift(a, s) /= 0)) error stop 5
s = -5
if (any(eoshift(a, s) /= 0)) error stop 6
m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
if (any(eoshift(m, 9999, 99, 1) /= 99)) error stop 7
if (any(eoshift(m, [4, -1], dim=2) /= reshape([0, 0, 0, 2, 0, 4], [2, 3]))) error stop 8
print *, "ok"
contains
subroutine eoshift_zero_size_01_dummy(x)
character(len=*), intent(in) :: x(:)
character(len=len(x)) :: y(size(x))
y = eoshift(x, 1)
if (size(y) /= 0) error stop 9
end subroutine
end program
