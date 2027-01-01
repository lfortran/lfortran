module read_component_of_array_01_mod
implicit none

type :: inner
    integer :: n = 0
    real(8) :: r(2) = 0
end type

type :: point
    real(8) :: x(3) = -1
    integer :: p = -1
    character(3) :: name = "---"
    type(inner) :: in(2)
    type(inner) :: one
end type

contains

subroutine read_rows(unit, a)
    integer, intent(in) :: unit
    type(point), intent(inout) :: a(:, 0:)
    integer :: iy
    do iy = 0, ubound(a, 2)
        read(unit, *) a(:, iy)%x(3)
    end do
end subroutine

end module

! The items are a component of each element of an array, which are not
! contiguous in memory
program read_component_of_array_01
use read_component_of_array_01_mod
implicit none

type(point), allocatable :: a(:, :)
type(point), allocatable, target :: b(:)
type(point), pointer :: q(:)
type(point) :: c(-1:1)
character(40) :: s
integer :: i, j, ios, k(3), k3(3)

allocate(a(3, 0:1), b(0:3))

open(10, status="scratch")
write(10, *) 1, 2, 3
write(10, *) 4, 5, 6
rewind(10)
call read_rows(10, a)
close(10)
do j = 0, 1
    do i = 1, 3
        if (abs(a(i, j)%x(3) - (i + 3*j)) > 1e-12_8) error stop 1
        if (any(abs(a(i, j)%x(1:2) + 1) > 1e-12_8)) error stop 2
        if (a(i, j)%p /= -1) error stop 3
    end do
end do

! Whole arrays, of any lower bound
s = "7 8 9"
read(s, *) c%p
if (any(c%p /= [7, 8, 9])) error stop 4
if (c(-1)%p /= 7 .or. c(1)%p /= 9) error stop 5
if (any(c%name /= "---")) error stop 6

s = "1 2 3 4 5 6"
read(s, *) a%p
if (any(a(:, 0)%p /= [1, 2, 3]) .or. any(a(:, 1)%p /= [4, 5, 6])) error stop 7

! A stride, a vector subscript, a rank-2 section and a list with other items
s = "102030"
read(s, "(3i2)") c(1:-1:-1)%p
if (any(c%p /= [30, 20, 10])) error stop 8

k = [1, -1, 0]
s = "5 6 7"
read(s, *) c(k)%p
if (any(c%p /= [6, 7, 5])) error stop 9

s = "4 11 12 21 22 5"
read(s, *) i, a(2:3, :)%x(1), j
if (i /= 4 .or. j /= 5) error stop 10
if (abs(a(2, 0)%x(1) - 11) > 1e-12_8 .or. abs(a(3, 0)%x(1) - 12) > 1e-12_8) error stop 11
if (abs(a(2, 1)%x(1) - 21) > 1e-12_8 .or. abs(a(3, 1)%x(1) - 22) > 1e-12_8) error stop 12
if (abs(a(1, 0)%x(1) + 1) > 1e-12_8) error stop 13

! Characters
s = "abcdefghi"
read(s, "(3a3)") c%name
if (c(-1)%name /= "abc" .or. c(0)%name /= "def" .or. c(1)%name /= "ghi") error stop 14

! Components of components
s = "1 2 3 4"
read(s, *) b%in(2)%n
do i = 0, 3
    if (b(i)%in(2)%n /= i + 1 .or. b(i)%in(1)%n /= 0) error stop 15
end do
read(s, *) b%one%r(2)
do i = 0, 3
    if (abs(b(i)%one%r(2) - (i + 1)) > 1e-12_8 .or. abs(b(i)%one%r(1)) > 1e-12_8) error stop 16
end do

! A vector subscript below an element of an array component. The vector and the
! component have different shapes
k3 = [3, 0, 2]
j = 2
s = "31 1 21"
read(s, *) b(k3)%in(2)%n
if (any([(b(i)%in(2)%n, i = 0, 3)] /= [1, 2, 21, 31])) error stop 24
if (any([(b(i)%in(1)%n, i = 0, 3)] /= 0)) error stop 25
s = "32 2 22"
read(s, *) b(k3)%in(j)%r(1)
if (any(abs([(b(i)%in(2)%r(1), i = 0, 3)] - [2, 0, 22, 32]) > 1e-12_8)) error stop 26

s = "8 9"
read(s, *) b(2)%in%r(1)
if (abs(b(2)%in(1)%r(1) - 8) > 1e-12_8 .or. abs(b(2)%in(2)%r(1) - 9) > 1e-12_8) error stop 17
if (abs(b(1)%in(1)%r(1)) > 1e-12_8) error stop 18

! A pointer, in an implied DO
q => b(3:0:-1)
s = "1 2 3 4 5 6 7 8"
read(s, *) (q(j:j+1)%x(2), q(j:j+1)%p, j = 1, 3, 2)
if (any([(b(i)%p, i = 0, 3)] /= [8, 7, 4, 3])) error stop 19
if (abs(b(3)%x(2) - 1) > 1e-12_8 .or. abs(b(0)%x(2) - 6) > 1e-12_8) error stop 20

! Unformatted, and an error in the middle of the items
open(10, status="scratch", form="unformatted")
write(10) 41, 42, 43
rewind(10)
read(10) c%p
if (any(c%p /= [41, 42, 43])) error stop 21
close(10)
s = "1 x 3"
read(s, *, iostat=ios) c%p
if (ios <= 0) error stop 22
if (c(1)%p /= 43) error stop 23

print *, "ok"
end program
