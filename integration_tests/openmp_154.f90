program openmp_154
! A variable an OpenMP clause names that is not a locality clause (shared,
! map) is one variable for all iterations on the device as well: what one
! iteration defines reaches the host.
implicit none
integer, parameter :: nb = 4096
integer :: i, n, x, y, b(nb)

n = nb
x = -1
!$omp parallel do shared(x, b)
do i = 1, n
    if (i == 5) x = 50
    b(i) = i
end do
!$omp end parallel do
print *, x
if (x /= 50) error stop 1
if (sum(b) /= n*(n + 1)/2) error stop 2

y = -1
!$omp target map(tofrom: b, y)
!$omp teams
!$omp distribute parallel do
do i = 1, n
    if (i == 5) y = 70
    b(i) = 3*i
end do
!$omp end distribute parallel do
!$omp end teams
!$omp end target
print *, y
if (y /= 70) error stop 3
if (sum(b) /= 3*(n*(n + 1)/2)) error stop 4
print *, "ok"
end program
