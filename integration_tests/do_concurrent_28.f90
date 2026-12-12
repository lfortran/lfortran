program do_concurrent_28
! A scalar every iteration defines before it references it is a temporary
! of the iteration: each thread has its own.
implicit none
integer, parameter :: n = 200000
real(8) :: b(n), t
integer :: i, k

do concurrent (i = 1:n)
    t = real(i, 8)
    do k = 1, 50
        t = t + 1
    end do
    b(i) = t
end do
do i = 1, n
    if (abs(b(i) - (real(i, 8) + 50)) > 1d-9) error stop
end do
print *, "ok"
end program
