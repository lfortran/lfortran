program openmp_124
    ! OpenMP clauses that are not separated by a blank
    implicit none
    integer :: i, x(10), y, z

    ! The `&` directly follows a clause, so joining the continuation lines
    ! gives `private(i)reduction(+:y)`
    y = 0
!$omp parallel do default(shared) private(i)&
!$omp &reduction(+:y)
    do i = 1, 10
        y = y + i
    end do
!$omp end parallel do
    if (y /= 55) error stop

    y = 0
    z = 1
!$omp parallel do private(i)reduction(+:y)reduction(*:z)
    do i = 1, 10
        y = y + 1
        if (mod(i, 5) == 0) z = z * 2
    end do
!$omp end parallel do
    if (y /= 10) error stop
    if (z /= 4) error stop

    x = 0
!$omp parallel do shared(x)schedule(static, 2)
    do i = 1, 10
        x(i) = 2 * i
    end do
!$omp end parallel do
    if (sum(x) /= 110) error stop
    print *, y, z, sum(x)
end program
