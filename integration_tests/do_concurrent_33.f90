module do_concurrent_33_m
implicit none
real(8) :: tmp
integer :: last = -1
end module

program do_concurrent_33
! A module variable used as a temporary of each iteration: each thread has
! its own copy, and what an iteration defines is stored back, so that the
! variable has a defined value after the loop where only one iteration
! defines it.
use do_concurrent_33_m, only: tmp, last
implicit none
integer, parameter :: n = 200000
real(8) :: b(n)
integer :: i, k

do concurrent (i = 1:n)
    tmp = real(i, 8)
    do k = 1, 50
        tmp = tmp + 1
    end do
    b(i) = tmp
    if (i == 1234) last = i
end do
do i = 1, n
    if (abs(b(i) - (real(i, 8) + 50)) > 1d-9) error stop
end do
if (last /= 1234) error stop
print *, "ok"
end program
