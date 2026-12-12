program openmp_associate_01
    implicit none
    integer :: a(10), b(10), i

    ! 1. Scalar expression associate with !$omp parallel do
    a = 0
    associate (n => size(a))
        !$omp parallel do default(none) private(i) shared(a)
        do i = 1, n
            a(i) = i
        end do
        !$omp end parallel do
    end associate
    if (sum(a) /= 55) error stop 1

    ! 2. Array variable associate with !$omp parallel do
    b = 0
    associate (arr => b, n => size(b))
        !$omp parallel do private(i)
        do i = 1, n
            arr(i) = 2 * i
        end do
        !$omp end parallel do
    end associate
    if (sum(b) /= 110) error stop 2

    ! 3. BLOCK containing nested ASSOCIATE with !$omp parallel do
    block
        integer :: local_arr(10)
        local_arr = 0
        associate (m => size(local_arr))
            !$omp parallel do private(i) shared(local_arr)
            do i = 1, m
                local_arr(i) = 3 * i
            end do
            !$omp end parallel do
        end associate
        if (sum(local_arr) /= 165) error stop 3
    end block

    ! 4. Nested ASSOCIATE inside ASSOCIATE
    a = 0
    associate (arr => a)
        associate (n => size(arr))
            !$omp parallel do private(i)
            do i = 1, n
                arr(i) = 4 * i
            end do
            !$omp end parallel do
        end associate
    end associate
    if (sum(a) /= 220) error stop 4

    ! 5. ASSOCIATE with !$omp parallel do inside a subroutine
    a = 0
    call fill_in_subroutine(a)
    if (sum(a) /= 550) error stop 5

    ! 6. Array expression associate with !$omp parallel do
    a = [(i, i = 1, 10)]
    b = 0
    associate (arr => a + 1)
        !$omp parallel do private(i) shared(b)
        do i = 1, 10
            b(i) = arr(i)
        end do
        !$omp end parallel do
    end associate
    if (sum(b) /= 65) error stop 6

    print *, "ok"
contains

    subroutine fill_in_subroutine(x)
        integer, intent(inout) :: x(:)
        integer :: j
        associate (n => size(x), y => x)
            !$omp parallel do private(j)
            do j = 1, n
                y(j) = 10 * j
            end do
            !$omp end parallel do
        end associate
    end subroutine fill_in_subroutine

end program openmp_associate_01
