program openmp_separate_compilation_02
    implicit none
    integer :: k(3, 4), s(4), i

    k = 0
    !$omp parallel do
    do i = 1, 4
        k(:, i) = [1, 2, 3]
    end do
    !$omp end parallel do

    do i = 1, 4
        if (k(1, i) /= 1 .or. k(2, i) /= 2 .or. k(3, i) /= 3) error stop 1
    end do

    s = 0
    !$omp parallel do
    do i = 1, 4
        s(i) = sum([1, 2, 3])
    end do
    !$omp end parallel do

    do i = 1, 4
        if (s(i) /= 6) error stop 2
    end do

    print *, "ok"
end program openmp_separate_compilation_02
