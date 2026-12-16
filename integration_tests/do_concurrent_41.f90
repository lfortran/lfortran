program do_concurrent_41
! A scalar that one iteration defines and the program reads after the loop
! has a copy in each thread, and what the iteration defines is stored back
! after every statement that defines it: an internal READ, its IOSTAT=, an
! intrinsic subroutine, an INQUIRE specifier, the parts of a complex
! number, and an assignment.
implicit none
integer, parameter :: n = 4096
integer :: i, x, ios, v, m, b(n)
logical :: op
complex(8) :: z
character(len=8) :: s(n)

do i = 1, n
    write(s(i), '(i8)') 100*i
end do
s(6) = 'abc'
x = -1
ios = -100
m = -1
op = .true.
z = (-1, -1)
do concurrent (i = 1:n)
    if (i == 5) then
        x = 0
        read(s(i), *) x
    end if
    if (i == 6) then
        ios = 0
        read(s(i), *, iostat=ios) v
    end if
    if (i == 3) then
        m = 0
        call mvbits(15, 0, 4, m, 0)
    end if
    if (i == 2) then
        op = .true.
        inquire(unit=97, opened=op)
    end if
    if (i == 4) then
        z = (0, 0)
        z%re = 5
        z%im = 6
    end if
    b(i) = i
end do
print *, x, ios, m, op, z
if (x /= 500) error stop 1
if (ios == 0) error stop 2
if (m /= 15) error stop 3
if (op) error stop 4
if (z /= (5d0, 6d0)) error stop 5
if (sum(b) /= n*(n + 1)/2) error stop 6
print *, "ok"
end program
