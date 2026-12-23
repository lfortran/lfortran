module openmp_do_private_02_m
    implicit none
contains
    subroutine fill_orphaned(a)
        integer, intent(inout) :: a(4)
        integer :: i, k
        k = 0
        !$omp do private(k)
        do i = 1, 4
            k = 5 - i
            associate(x => a(k))
                x = i
            end associate
        end do
        !$omp end do
        if (k /= 0) error stop "orphaned do private(k) modified outer k"
    end subroutine fill_orphaned
end module openmp_do_private_02_m

program openmp_do_private_02
    use openmp_do_private_02_m
    implicit none
    integer :: a(4), i, k, s

    ! 1. omp do private(k) inside omp parallel: array element associate selector
    a = 0
    k = 0
    !$omp parallel num_threads(4) shared(a, k)
    !$omp do private(k)
    do i = 1, 4
        k = 5 - i
        associate(x => a(k))
            x = i
        end associate
    end do
    !$omp end do
    !$omp end parallel
    if (any(a /= [4, 3, 2, 1])) error stop 1
    if (k /= 0) error stop 2

    ! 2. Scalar associate selector referencing private(k) directly
    a = 0
    k = 0
    !$omp parallel num_threads(4) shared(a, k)
    !$omp do private(k)
    do i = 1, 4
        k = i * 10
        associate(p => k)
            a(i) = p
            p = -99
        end associate
    end do
    !$omp end do
    !$omp end parallel
    if (any(a /= [10, 20, 30, 40])) error stop 3
    if (k /= 0) error stop 4

    ! 3. Orphaned omp do private(k) in a module procedure
    a = 0
    !$omp parallel num_threads(4) shared(a)
    call fill_orphaned(a)
    !$omp end parallel
    if (any(a /= [4, 3, 2, 1])) error stop 5

    ! 4. Nested associate and reduction(+:s) in omp do
    k = 0
    s = 0
    !$omp parallel num_threads(4) shared(k, s)
    !$omp do private(k) reduction(+:s)
    do i = 1, 10
        k = i
        associate(acc => s)
            associate(val => k)
                acc = acc + val
            end associate
        end associate
    end do
    !$omp end do
    !$omp end parallel
    if (s /= 55) error stop 6
    if (k /= 0) error stop 7

    ! 5. Associate inside omp single private(k)
    a = 0
    k = 0
    !$omp parallel num_threads(4) shared(a, k)
    !$omp single private(k)
    k = 3
    associate(x => a(k))
        x = 77
    end associate
    !$omp end single
    !$omp end parallel
    if (a(3) /= 77) error stop 8
    if (k /= 0) error stop 9

    print *, "ok"
end program openmp_do_private_02
