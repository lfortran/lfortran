program openmp_atomic_privatize_02
! With --fast, the updates in a loop are gathered in a variable of each thread.
! They can be beside or inside a SELECT CASE that has ranges.
implicit none
integer, parameter :: n = 1000
integer :: i, s, t, u, v, w

! Beside
s = 0
!$omp parallel do private(w)
do i = 1, n
    !$omp atomic
    s = s + i
    select case (mod(i, 5))
    case (1:2)
        w = 1
    case (3)
        w = 2
    case (4:)
        w = 3
    end select
end do
!$omp end parallel do
if (s /= n*(n + 1)/2) error stop 1

! Inside, under all kinds of ranges
s = 0; t = 0; u = 0; v = 0
!$omp parallel do
do i = 1, n
    select case (mod(i, 10))
    case (:1)
        !$omp atomic
        s = s + 1
    case (2:4, 6)
        !$omp atomic
        t = t + 1
    case (8:)
        if (i > 0) then
            !$omp atomic
            u = u + 1
        end if
    case (5)
        !$omp atomic
        v = v + 1
    case default
        !$omp atomic
        v = v - 1
    end select
end do
!$omp end parallel do
if (s /= 2*n/10) error stop 2
if (t /= 4*n/10) error stop 3
if (u /= 2*n/10) error stop 4
if (v /= 0) error stop 5
print *, "ok"
end program
