! A scalar read after a `do concurrent` that one iteration defines inside
! an inner construct of the loop, while the index of an inner DO loop is
! live after the loop too: both are variables of the host or of the module,
! which the caller may read. The store of the scalar has to follow the
! inner construct, whatever else is stored after it.
module gpu_liveout_19_m
implicit none
integer, parameter :: n = 2048
real :: x(n), y(n)
real :: t
integer :: k, l, m

contains

pure subroutine set_to(v, w)
real, intent(out) :: v
real, intent(in) :: w
v = w
end subroutine

pure subroutine add_to(v, w)
real, intent(inout) :: v
real, intent(in) :: w
v = v + w
end subroutine

! The scalar in an inner DO loop whose index is live.
subroutine in_do()
integer :: i
do concurrent (i = 1:n)
    y(i) = x(i)
    do k = 1, 3
        if (i == 5 .and. k == 2) t = x(i)
    end do
end do
end subroutine

! The same in a DO WHILE loop.
subroutine in_do_while()
integer :: i
do concurrent (i = 1:n)
    y(i) = x(i)
    k = 0
    do while (k < 3)
        k = k + 1
        if (i == 6 .and. k == 2) t = x(i)
    end do
end do
end subroutine

! The same in a DO loop under an IF.
subroutine in_if()
integer :: i
do concurrent (i = 1:n)
    y(i) = x(i)
    if (x(i) > 0) then
        do k = 1, 3
            if (i == 7 .and. k == 2) t = x(i)
        end do
    end if
end do
end subroutine

! The same in a DO loop in a BLOCK construct.
subroutine in_block()
integer :: i
do concurrent (i = 1:n)
    y(i) = x(i)
    block
        do k = 1, 3
            if (i == 8 .and. k == 2) t = x(i)
        end do
    end block
end do
end subroutine

! Two nested DO loops, both with a live index.
subroutine in_nested_do()
integer :: i
do concurrent (i = 1:n)
    y(i) = x(i)
    do k = 1, 3
        do l = 1, 2
            if (i == 9 .and. k == 2 .and. l == 1) t = x(i)
        end do
    end do
end do
end subroutine

! Two DO loops one after the other, both with a live index.
subroutine in_two_do()
integer :: i
do concurrent (i = 1:n)
    y(i) = x(i)
    do k = 1, 3
        if (i == 10 .and. k == 2) t = x(i)
    end do
    do l = 1, 2
        if (i == 11 .and. l == 2) m = i
    end do
end do
end subroutine

! The scalar defined by a call: an intent(out) and an intent(inout) dummy.
subroutine in_do_call()
integer :: i
do concurrent (i = 1:n)
    y(i) = x(i)
    do k = 1, 3
        if (i == 12 .and. k == 2) call set_to(t, x(i))
    end do
end do
end subroutine

subroutine in_do_call_inout()
integer :: i
do concurrent (i = 1:n)
    y(i) = x(i)
    do k = 1, 3
        if (i == 13 .and. k == 2) call add_to(t, x(i))
    end do
end do
end subroutine

end module

program gpu_liveout_19
use gpu_liveout_19_m
implicit none
real :: s
integer :: i, j
do i = 1, n
    x(i) = i
end do

t = -1
call in_do()
if (t /= 5) error stop 1

t = -1
call in_do_while()
if (t /= 6) error stop 2

t = -1
call in_if()
if (t /= 7) error stop 3

t = -1
call in_block()
if (t /= 8) error stop 4

t = -1
call in_nested_do()
if (t /= 9) error stop 5

t = -1
m = -1
call in_two_do()
if (t /= 10) error stop 6
if (m /= 11) error stop 7

t = -1
call in_do_call()
if (t /= 12) error stop 8

t = 1
call in_do_call_inout()
if (t /= 14) error stop 9

if (any(y /= x)) error stop 10

! The program's own variables: a contained procedure defines them.
s = -1
j = -1
call work()
if (s /= 15) error stop 11
print *, t, m, s
print *, "ok"

contains

subroutine work()
do concurrent (i = 1:n)
    y(i) = x(i)
    do j = 1, 3
        if (i == 15 .and. j == 2) s = x(i)
    end do
end do
end subroutine

end program
