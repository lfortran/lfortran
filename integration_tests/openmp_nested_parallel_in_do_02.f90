program openmp_nested_parallel_in_do_02
! A parallel region nested in a region with a reduction clause has reductions
! of its own only, and leaves those of the enclosing region intact.
implicit none
integer, parameter :: n = 40
integer :: i, j, r, t, big, total(3), y(4, n)

r = 5
y = 0
!$omp parallel do num_threads(4) reduction(+:r)
do i = 1, n
    !$omp parallel do num_threads(2)
    do j = 1, 4
        y(j, i) = i + j
    end do
    !$omp end parallel do
    r = r + 1
end do
!$omp end parallel do
if (r /= 5 + n) error stop 1
if (sum(y) /= 4*n*(n + 1)/2 + 10*n) error stop 2

! The nested region reduces a private variable of the enclosing one
r = 0
!$omp parallel do num_threads(4) reduction(+:r) private(t)
do i = 1, n
    t = 0
    !$omp parallel do num_threads(2) reduction(+:t)
    do j = 1, 4
        t = t + j
    end do
    !$omp end parallel do
    r = r + t
end do
!$omp end parallel do
if (r /= 10*n) error stop 3

! The nested region reduces the reduction variable of the enclosing one
r = 0
!$omp parallel do num_threads(4) reduction(+:r)
do i = 1, n
    !$omp parallel do num_threads(2) reduction(+:r)
    do j = 1, 4
        r = r + j
    end do
    !$omp end parallel do
end do
!$omp end parallel do
if (r /= 10*n) error stop 4

! Several reductions, one of an array
r = 1
big = 0
total = 0
!$omp parallel do num_threads(4) reduction(+:r, total) reduction(max:big)
do i = 1, n
    !$omp parallel do num_threads(2)
    do j = 1, 4
        y(j, i) = -i
    end do
    !$omp end parallel do
    r = r + 1
    big = max(big, i)
    total = total + i
end do
!$omp end parallel do
if (r /= 1 + n) error stop 5
if (big /= n) error stop 6
if (any(total /= n*(n + 1)/2)) error stop 7
if (sum(y) /= -4*n*(n + 1)/2) error stop 8
print *, "ok"
end program
