program cshift_zero_size_01
implicit none
integer :: e(0), b(0), z(0, 3), r(0, 3), a(4), m(2, 3), s
character(len=5) :: c(0), d(0)
s = 1
b = cshift(e, 1)
if (size(b) /= 0) error stop 1
b = cshift(e, -s)
if (size(b) /= 0) error stop 2
d = cshift(c, 1)
if (size(d) /= 0) error stop 3
call cshift_zero_size_01_dummy(c)
! gfortran -fcheck=all wrongly stops here: "SHIFT ... should not be zero-sized"
r = cshift(z, [1, -1, 2], 1)
if (size(r) /= 0) error stop 4
! a shift larger than the extent
a = [1, 2, 3, 4]
s = 6
if (any(cshift(a, s) /= [3, 4, 1, 2])) error stop 5
s = -5
if (any(cshift(a, s) /= [4, 1, 2, 3])) error stop 6
m = reshape([1, 2, 3, 4, 5, 6], [2, 3])
if (any(cshift(m, [5, -4], 2) /= reshape([5, 6, 1, 2, 3, 4], [2, 3]))) error stop 7
print *, "ok"
contains
subroutine cshift_zero_size_01_dummy(x)
character(len=*), intent(in) :: x(:)
character(len=len(x)) :: y(size(x))
y = cshift(x, 1)
if (size(y) /= 0) error stop 8
end subroutine
end program
