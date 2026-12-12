module do_concurrent_42_m
implicit none
contains

! Defines `x` only in the first iteration, and leaves it as it was in all
! the others, after an amount of work that grows with the iteration.
pure subroutine maybe_set(x, i)
    integer, intent(inout) :: x
    integer, intent(in) :: i
    real(8) :: s
    integer :: k
    s = 0
    do k = 1, 20*i
        s = s + sqrt(real(k, 8))
    end do
    if (i == 1 .and. s > 0) x = 1001
end subroutine

end module

program do_concurrent_42
! A scalar that a call may define or leave as it was, which one iteration
! defines and the program reads after the loop: a thread whose call left
! its copy as it was stores nothing back over what the iteration that
! defined it stored, although its later iterations finish last.
use do_concurrent_42_m, only: maybe_set
implicit none
integer, parameter :: n = 2000
integer :: i, x, b(n)

x = -1
do concurrent (i = 1:n)
    call maybe_set(x, i)
    b(i) = i
end do
print *, x
if (x /= 1001) error stop 1
if (sum(b) /= n*(n + 1)/2) error stop 2
print *, "ok"
end program
