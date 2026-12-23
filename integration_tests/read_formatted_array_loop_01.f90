program read_formatted_array_loop_01
! A formatted READ into an array must not use more stack on every iteration.
implicit none
type :: t
    integer :: v(3)
end type
integer, parameter :: niter = 400000
type(t) :: x
integer :: i, n
integer :: a(4), b(2,2)
integer, allocatable :: c(:)
integer, pointer :: p(:)
real(8) :: r(4)
character(2) :: w(4)
character(16) :: s, sr

s = " 1 2 3 4"
sr = "1.5 2.5 3.5 4.5 "
allocate(c(4), p(4))
a = 0
b = 0
c = 0
p = 0
r = 0
w = ""
x%v = 0
n = 0
do i = 1, niter
    read(s, '(4i2)') a
    read(sr, '(4f4.0)') r
    read(s, '(4i2)') b
    read(s, '(4i2)') c
    read(s, '(4i2)') p
    read(s, '(4a2)') w
    read(s, '(4i2)') n, x%v
end do
if (any(a /= [1, 2, 3, 4])) error stop 1
if (any(abs(r - [1.5d0, 2.5d0, 3.5d0, 4.5d0]) > 1d-12)) error stop 2
if (any(b /= reshape([1, 2, 3, 4], [2, 2]))) error stop 3
if (any(c /= [1, 2, 3, 4])) error stop 4
if (any(p /= [1, 2, 3, 4])) error stop 5
if (any(w /= [" 1", " 2", " 3", " 4"])) error stop 6
if (n /= 1 .or. any(x%v /= [2, 3, 4])) error stop 7

b = 0
a = 0
do i = 1, niter
    read(s, '(4i2)') b(1,:), a(1:3:2)
end do
if (any(b(1,:) /= [1, 2]) .or. any(b(2,:) /= 0)) error stop 8
if (any(a /= [3, 0, 4, 0])) error stop 9
deallocate(c, p)
print *, "ok"
end program
