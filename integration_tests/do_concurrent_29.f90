program do_concurrent_29
! An array every iteration defines whole before it references it is a
! temporary of the iteration: by an inner loop over its full extent, and
! by a whole-array assignment.
implicit none
integer, parameter :: n = 100000, m = 8
real(8) :: b(n), c(n), t(m), u(m)
integer :: i, k

do concurrent (i = 1:n)
    do k = 1, m
        t(k) = real(i, 8) + k
    end do
    b(i) = sum(t)
end do
do concurrent (i = 1:n)
    u = real(i, 8)
    c(i) = sum(u)
end do
do i = 1, n
    if (abs(b(i) - (m*real(i, 8) + m*(m + 1)/2)) > 1d-9) error stop
    if (abs(c(i) - m*real(i, 8)) > 1d-9) error stop
end do
print *, "ok"
end program
