! CSHIFT, EOSHIFT with BOUNDARY and TRANSPOSE of arrays of a derived type
! with an allocatable component
program cshift_eoshift_transpose_struct_01
implicit none
type :: t
    integer, allocatable :: a(:)
    integer :: i
end type
type(t) :: x(3), y(3), z(2,3), z2(2,3), w(3,2), b
integer :: i, j, k

do k = 1, 3
    x(k)%i = k
    allocate(x(k)%a(2))
    x(k)%a = [k, 10*k]
end do

y = cshift(x, 1)
if (any(y%i /= [2, 3, 1])) error stop 1
if (any(y(1)%a /= [2, 20])) error stop 2
y = cshift(x, -1)
if (any(y%i /= [3, 1, 2])) error stop 3
if (any(y(1)%a /= [3, 30])) error stop 4

b%i = -1
allocate(b%a(1))
b%a = [9]
y = eoshift(x, 1, b)
if (any(y%i /= [2, 3, -1])) error stop 5
if (any(y(2)%a /= [3, 30])) error stop 6
if (size(y(3)%a) /= 1) error stop 7
if (y(3)%a(1) /= 9) error stop 8

k = 0
do j = 1, 3
    do i = 1, 2
        k = k + 1
        z(i, j)%i = k
        allocate(z(i, j)%a(2))
        z(i, j)%a = [k, -k]
    end do
end do
w = transpose(z)
if (w(3, 2)%i /= 6 .or. w(1, 2)%i /= 2 .or. w(2, 1)%i /= 3) error stop 9
if (any(w(2, 1)%a /= [3, -3])) error stop 10
z2 = cshift(z, 1, 2)
if (any(z2(1, :)%i /= [3, 5, 1])) error stop 11
if (any(z2(2, 3)%a /= [2, -2])) error stop 12
z2 = eoshift(z, -1, b, 2)
if (any(z2(2, :)%i /= [-1, 2, 4])) error stop 13
if (any(z2(1, 1)%a /= [9])) error stop 14
print *, "ok"
end program
