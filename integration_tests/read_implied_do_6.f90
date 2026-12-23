program read_implied_do_6
! READ of (a(i), i=m,n) where the elements are not next to each other in
! memory: a strided pointer or assumed-shape array, and an array that is
! itself selected by the loop variable. Also null values in an internal unit.
implicit none
type box
    integer :: a(3)
    character(3) :: t(3)
end type
type(box) :: b(3)
integer, target :: x(6)
real(8), target :: r(6)
logical, target :: l(6)
integer, pointer :: p(:)
real(8), pointer :: q(:)
logical, pointer :: lp(:)
character(20) :: s
character(3) :: t(3)
integer :: u, i, n

open(newunit=u, status="scratch", form="unformatted")
write(u) 3, 1, 2, 3
write(u) 2, 1.5d0, 2.5d0
write(u) 3, .true., .false., .true.
write(u) 3, 7, 8, 9
write(u) 3, 1, 2, 3
write(u) 3, "abc", "def", "ghi"
rewind(u)

x = 0
p => x(2:6:2)
n = 0
read(u) n, (p(i), i=1,n)
if (any(x /= [0, 1, 0, 2, 0, 3])) error stop 1

! Negative stride, starting at the second element
r = 0
q => r(6:1:-2)
read(u) n, (q(i), i=2,n+1)
if (any(r /= [0d0, 2.5d0, 0d0, 1.5d0, 0d0, 0d0])) error stop 2

l = .false.
lp => l(1:5:2)
read(u) n, (lp(i), i=1,n)
if (any(l .neqv. [.true., .false., .false., .false., .true., .false.])) error stop 3

x = 0
call read_section(x(1:5:2))
if (any(x /= [7, 0, 8, 0, 9, 0])) error stop 4

do i = 1, 3
    b(i)%a = 0
    b(i)%t = "-"
end do
i = 1
read(u) n, (b(i)%a(i), i=1,n)
if (any(b(1)%a /= [1, 0, 0])) error stop 5
if (any(b(2)%a /= [0, 2, 0])) error stop 6
if (any(b(3)%a /= [0, 0, 3])) error stop 7
i = 1
read(u) n, (b(i)%t(i), i=1,n)
if (any(b(1)%t /= ["abc", "-  ", "-  "])) error stop 8
if (any(b(2)%t /= ["-  ", "def", "-  "])) error stop 9
if (any(b(3)%t /= ["-  ", "-  ", "ghi"])) error stop 10
close(u)

! List-directed, external and internal
open(newunit=u, status="scratch")
write(u, "(a)") "3 4 5 6"
rewind(u)
x = 0
read(u, *) n, (p(i), i=1,n)
if (any(x /= [0, 4, 0, 5, 0, 6])) error stop 11
close(u)
s = "3 7 8 9"
x = 0
read(s, *) n, (p(i), i=1,n)
if (any(x /= [0, 7, 0, 8, 0, 9])) error stop 12

! A null value leaves the element unchanged
s = "3 x,,z 9"
t = "-"
read(s, *) n, (t(i), i=1,n), x(1)
if (any(t /= ["x  ", "-  ", "z  "])) error stop 13
if (x(1) /= 9) error stop 14

contains

    subroutine read_section(a)
    integer, intent(inout) :: a(0:)
    integer :: j, m
    read(u) m, (a(j), j=0,m-1)
    end subroutine

end program
