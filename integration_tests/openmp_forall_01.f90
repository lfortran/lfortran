program openmp_forall_01
! Masked FORALL statements inside OpenMP regions that are not a loop
implicit none
integer, parameter :: n = 50
integer :: a(n), b(n), c(4, 3), i, k, last
logical :: on(n)

last = n
on = [(mod(i, 3) /= 0, i = 1, n)]
b = [(7*i, i = 1, n)]

! one thread executes the statement in each region
a = 0
!$omp parallel num_threads(1)
forall (i = 1:last, on(i)) a(i) = b(i)
!$omp end parallel
call check(1)

a = 0
!$omp parallel
!$omp single
forall (i = 1:last, on(i)) a(i) = b(i)
!$omp end single
!$omp end parallel
call check(2)

a = 0
!$omp parallel
!$omp workshare
forall (i = 1:last, on(i)) a(i) = b(i)
!$omp end workshare
!$omp end parallel
call check(3)

a = 0
!$omp parallel private(k) num_threads(1)
do k = 1, 2
    if (last > 0) then
        forall (i = 1:last, on(i)) a(i) = b(i)
    end if
end do
!$omp end parallel
call check(4)

! two index variables, the mask reads what is assigned
a = b
!$omp parallel num_threads(1)
forall (i = 1:5, k = 0:9, on(i + 5*k) .and. a(i + 5*k) > 7) &
    a(i + 5*k) = a(n + 1 - i - 5*k)
!$omp end parallel
do i = 1, n
    if (on(i) .and. i > 1) then
        if (a(i) /= 7*(n + 1 - i)) error stop 5
    else
        if (a(i) /= 7*i) error stop 6
    end if
end do

! a shared variable as subscript
c = 1
!$omp parallel num_threads(1)
k = 2
forall (i = 1:4) c(i, k) = c(i, k) + i
!$omp end parallel
if (any(c /= reshape([1, 1, 1, 1, 2, 3, 4, 5, 1, 1, 1, 1], [4, 3]))) error stop 7
print *, "ok"

contains

    subroutine check(code)
    integer, intent(in) :: code
    integer :: j
    do j = 1, n
        if (a(j) /= merge(7*j, 0, mod(j, 3) /= 0)) error stop code
    end do
    end subroutine

end program
