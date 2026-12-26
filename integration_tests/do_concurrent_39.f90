program do_concurrent_39
! A work array an iteration fills only in part, as far as an extent that
! depends on the iteration, is a temporary of the iteration: each thread
! has a copy of its own.
implicit none
integer, parameter :: n = 200000, m = 16
real(8) :: t(m), b(n), s
integer :: i, j, k, nbad

t = 0
do concurrent (i = 1:n)
    k = mod(i, m) + 1
    do j = 1, k
        t(j) = real(i, 8) + j
    end do
    s = 0
    do j = 1, k
        s = s + t(j)
    end do
    b(i) = s
end do
nbad = 0
do i = 1, n
    k = mod(i, m) + 1
    if (abs(b(i) - (k*real(i, 8) + k*(k + 1)/2)) > 1d-6) nbad = nbad + 1
end do
print *, "wrong elements:", nbad
if (nbad /= 0) error stop 1
print *, "ok"
end program
