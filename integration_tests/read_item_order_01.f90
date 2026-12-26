! The items of an unformatted or list-directed READ are processed in order: a
! bound or a subscript of an item can use the value of an item before it
! (F2023 12.6.3). The items here are arrays, sections, implied DO loops and
! components, on every kind of file.
module read_item_order_01_m
implicit none
type :: cell
    integer :: k = 0
    real :: w(4) = 0
end type
integer :: shared = 1
contains
    integer function twice(k)
        integer, intent(in) :: k
        twice = 2*k
    end function
    integer function from_module()
        from_module = shared
    end function
    subroutine check_vectors(u)
        integer, intent(in) :: u
        integer :: n, i, idx(3), a(6)
        n = 1; idx = 1; a = 0
        read(u) n, idx, a(idx(n:1:-1)), i
        if (n /= 3 .or. i /= 9) error stop
        if (any(a /= [0, 10, 0, 20, 0, 30])) error stop
    end subroutine
end module

program read_item_order_01
use read_item_order_01_m
implicit none
integer :: u, n, m, i, j, k, a(6), b(3, 4)
integer, allocatable :: c(:)
integer, pointer :: p(:)
real(8) :: x(4)
character(4) :: s(3)
logical :: l(3)
complex :: z(2)
type(cell) :: t(3)
character(60) :: line, lines(3)

! Sequential unformatted
open(newunit=u, status="scratch", form="unformatted")
write(u) 3, 11, 12, 13
write(u) 3, 21, 22, 23
write(u) 2, 4, 6
write(u) 2, 1.5, 2.5, 3
write(u) 3, "abcd", "efgh", "ijkl", .true., .false., .true.
write(u) 3, 1, 2, 3, 7
write(u) 2, 3, 1, 2, 3, 4, 5, 6, 50
write(u) 3, 5, 6
rewind(u)
n = 1; a = 0
read(u) n, a(1:n)
if (n /= 3 .or. any(a /= [11, 12, 13, 0, 0, 0])) error stop
n = 1; a = 0; i = 0
read(u) n, (a(i), i=1,n)
if (any(a /= [21, 22, 23, 0, 0, 0]) .or. i /= 4) error stop
n = 1; a = 0
read(u) n, a(n:twice(n):n)
if (any(a /= [0, 4, 0, 6, 0, 0])) error stop
n = 1
read(u) n, t(n)%w(n:n+1), t(n)%k
if (any(t(2)%w /= [0., 1.5, 2.5, 0.]) .or. t(2)%k /= 3) error stop
n = 1; s = "----"; l = .false.
read(u) n, s(1:n), l(1:n)
if (any(s /= ["abcd", "efgh", "ijkl"]) .or. .not. l(1) .or. l(2) .or. .not. l(3)) error stop
shared = 1; a = 0; m = 0
read(u) shared, a(1:from_module()), m
if (any(a /= [1, 2, 3, 0, 0, 0]) .or. m /= 7) error stop
n = 1; m = 1; b = 0; k = 0
read(u) n, m, ((b(i, j), i=1,n), j=1,m), k
if (any(reshape(b, [12]) /= [1, 2, 0, 3, 4, 0, 5, 6, 0, 0, 0, 0])) error stop
if (i /= 3 .or. j /= 4 .or. k /= 50) error stop
! An item in a loop defines a subscript of the next item
a = 0
read(u) (k, a(k), i=1,1), n
if (k /= 3 .or. a(3) /= 5 .or. n /= 6) error stop
close(u)

open(newunit=u, status="scratch", form="unformatted")
write(u) 3, 6, 4, 2, 10, 20, 30, 9
rewind(u)
call check_vectors(u)
close(u)

! Stream, with POS=
open(newunit=u, status="scratch", form="unformatted", access="stream")
write(u) 77, 2, 1.5d0, 2.5d0, 3, 8, 9
allocate(c(3))
n = 1; x = 0; c = 0; m = 0
read(u, pos=5) n, x(1:n), m, c(m), c(m-1)
if (n /= 2 .or. any(x /= [1.5d0, 2.5d0, 0d0, 0d0]) .or. any(c /= [0, 9, 8])) error stop
close(u)

! Direct
open(newunit=u, status="scratch", form="unformatted", access="direct", recl=40)
write(u, rec=2) 2, (1., 2.), (3., 4.)
write(u, rec=1) 3, 7, 8, 9
n = 1; z = 0
read(u, rec=2) n, z(1:n)
if (any(z /= [(1., 2.), (3., 4.)])) error stop
allocate(p(6)); p = 0; n = 1
read(u, rec=1) n, p(2*n:2:-2)
if (any(p /= [0, 9, 0, 8, 0, 7])) error stop
deallocate(p)
close(u)

! List-directed, external
open(newunit=u, status="scratch")
write(u, "(a)") "3 11 12", "13 5", "2 3, 1 2 3", "4 5 6 'ab' 'cd'", "3 2*8 9 4*1"
rewind(u)
n = 1; a = 0; m = 0
read(u, *) n, a(1:n), m
if (any(a /= [11, 12, 13, 0, 0, 0]) .or. m /= 5) error stop
n = 1; m = 1; b = 0; s = "----"
read(u, *) n, m, ((b(i, j), i=1,n), j=1,m), s(n:m)
if (any(reshape(b, [12]) /= [1, 2, 0, 3, 4, 0, 5, 6, 0, 0, 0, 0])) error stop
if (s(1) /= "----" .or. s(2) /= "ab" .or. s(3) /= "cd") error stop
n = 1; a = 0; b = 0
read(u, *) n, a(1:n), b(1:2, 1:n-1)
if (any(a /= [8, 8, 9, 0, 0, 0]) .or. sum(b) /= 4 .or. any(b(1:2, 1:2) /= 1)) error stop
close(u)

! List-directed, internal
line = "3 11 12 13 2 x1 x2"
n = 1; a = 0; m = 0; s = "----"
read(line, *) n, a(1:n), m, s(1:m)
if (any(a /= [11, 12, 13, 0, 0, 0]) .or. m /= 2) error stop
if (s(1) /= "x1" .or. s(2) /= "x2" .or. s(3) /= "----") error stop
lines(1) = "2 2 5"; lines(2) = "6 7"; lines(3) = "8 1 'y',, 'z'"
n = 1; m = 1; b = 0; k = 0
read(lines, *) n, m, ((b(i, j), i=1,n), j=1,m), k, (s(i), i=1,n+1)
if (any(reshape(b(1:2, 1:2), [4]) /= [5, 6, 7, 8]) .or. k /= 1) error stop
if (s(1) /= "y" .or. s(2) /= "x2" .or. s(3) /= "z" .or. i /= 4) error stop
line = "2 1.5 7 3.5 9"
n = 1
do i = 1, 3
    t(i)%k = 0; t(i)%w = 0
end do
read(line, *) n, (t(i)%w(n), t(i)%k, i=1,n)
if (t(1)%w(2) /= 1.5 .or. t(1)%k /= 7 .or. t(2)%w(2) /= 3.5 .or. t(2)%k /= 9) error stop
print *, "ok"
end program
