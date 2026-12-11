program openmp_141
    implicit none
    integer, parameter :: dp = kind(1.0d0)

    call test_fixed_size_1d()
    call test_fixed_size_2d()
    call test_explicit_shape_dummy()
    call test_assumed_shape_dummy_2d()
    call test_allocatable_arrays()
    call test_worksharing_do_reduction()

    print *, "ok"

contains

    subroutine test_fixed_size_1d()
        integer :: i
        integer :: arr(2), prod(3), mx(2), mn(2)
        real(dp) :: rmx(2)

        ! Non-zero initial value must be preserved in the reduction
        arr = [100, 200]
        !$omp parallel do reduction(+:arr)
        do i = 1, 10
            arr(1) = arr(1) + 1
            arr(2) = arr(2) + i
        end do
        !$omp end parallel do
        if (arr(1) /= 110 .or. arr(2) /= 255) error stop 1

        prod = [2, 1, 3]
        !$omp parallel do reduction(*:prod)
        do i = 1, 4
            prod(1) = prod(1) * 2
            prod(2) = prod(2) * i
            prod(3) = prod(3) * 1
        end do
        !$omp end parallel do
        if (prod(1) /= 32 .or. prod(2) /= 24 .or. prod(3) /= 3) error stop 2

        mx = [-100, 50]
        mn = [100, -50]
        rmx = [-100.0_dp, -100.0_dp]
        !$omp parallel do reduction(max:mx, rmx) reduction(min:mn)
        do i = 1, 10
            mx(1) = max(mx(1), i - 20)
            mx(2) = max(mx(2), i)
            mn(1) = min(mn(1), i)
            mn(2) = min(mn(2), i - 20)
            rmx(1) = max(rmx(1), real(i - 20, dp))
            rmx(2) = max(rmx(2), real(i, dp))
        end do
        !$omp end parallel do
        if (mx(1) /= -10 .or. mx(2) /= 50) error stop 3
        if (mn(1) /= 1 .or. mn(2) /= -50) error stop 4
        if (abs(rmx(1) - (-10.0_dp)) > 1.0e-12_dp) error stop 5
        if (abs(rmx(2) - 10.0_dp) > 1.0e-12_dp) error stop 6
    end subroutine test_fixed_size_1d

    subroutine test_fixed_size_2d()
        integer :: i, j, k
        real(dp) :: mat(2, 3)

        mat = 1.0_dp
        !$omp parallel do private(i, j, k) reduction(+:mat)
        do k = 1, 8
            do j = 1, 3
                do i = 1, 2
                    mat(i, j) = mat(i, j) + real(i + 10 * j, dp)
                end do
            end do
        end do
        !$omp end parallel do

        do j = 1, 3
            do i = 1, 2
                if (abs(mat(i, j) - (1.0_dp + 8.0_dp * real(i + 10 * j, dp))) > 1.0e-12_dp) error stop 7
            end do
        end do
    end subroutine test_fixed_size_2d

    subroutine compute_explicit(n, trace)
        integer, intent(in) :: n
        real(dp), intent(inout) :: trace(n)
        integer :: i, j

        !$omp parallel do default(none) shared(n) private(i, j) reduction(+:trace)
        do j = 1, 10
            do i = 1, n
                trace(i) = trace(i) + real(i, dp)
            end do
        end do
        !$omp end parallel do
    end subroutine compute_explicit

    subroutine test_explicit_shape_dummy()
        real(dp) :: trace(4)
        integer :: i

        trace = 5.0_dp
        call compute_explicit(4, trace)
        do i = 1, 4
            if (abs(trace(i) - (5.0_dp + 10.0_dp * real(i, dp))) > 1.0e-12_dp) error stop 8
        end do
    end subroutine test_explicit_shape_dummy

    subroutine compute_assumed_2d(overlap)
        real(dp), intent(inout) :: overlap(:,:)
        integer :: i, j, k, n1, n2

        n1 = size(overlap, 1)
        n2 = size(overlap, 2)
        !$omp parallel do default(none) shared(n1, n2) private(i, j, k) reduction(+:overlap)
        do k = 1, 6
            do j = 1, n2
                do i = 1, n1
                    overlap(i, j) = overlap(i, j) + real(i * j, dp)
                end do
            end do
        end do
        !$omp end parallel do
    end subroutine compute_assumed_2d

    subroutine test_assumed_shape_dummy_2d()
        real(dp) :: overlap(3, 4)
        integer :: i, j

        overlap = 2.0_dp
        call compute_assumed_2d(overlap)
        do j = 1, 4
            do i = 1, 3
                if (abs(overlap(i, j) - (2.0_dp + 6.0_dp * real(i * j, dp))) > 1.0e-12_dp) error stop 9
            end do
        end do
    end subroutine test_assumed_shape_dummy_2d

    subroutine test_allocatable_arrays()
        real(dp), allocatable :: a(:), b(:,:)
        integer :: i, j, k

        allocate(a(-2:3))
        a = 3.0_dp
        !$omp parallel do private(i, k) reduction(+:a)
        do k = 1, 5
            do i = -2, 3
                a(i) = a(i) + real(i + 3, dp)
            end do
        end do
        !$omp end parallel do
        do i = -2, 3
            if (abs(a(i) - (3.0_dp + 5.0_dp * real(i + 3, dp))) > 1.0e-12_dp) error stop 10
        end do
        deallocate(a)

        allocate(b(2, 3))
        b = 0.5_dp
        !$omp parallel do private(i, j, k) reduction(+:b)
        do k = 1, 4
            do j = 1, 3
                do i = 1, 2
                    b(i, j) = b(i, j) + real(i + j, dp)
                end do
            end do
        end do
        !$omp end parallel do
        do j = 1, 3
            do i = 1, 2
                if (abs(b(i, j) - (0.5_dp + 4.0_dp * real(i + j, dp))) > 1.0e-12_dp) error stop 11
            end do
        end do
        deallocate(b)
    end subroutine test_allocatable_arrays

    subroutine test_worksharing_do_reduction()
        integer :: i
        integer :: arr(3)

        arr = [10, 20, 30]
        !$omp parallel shared(arr) private(i)
        !$omp do reduction(+:arr)
        do i = 1, 10
            arr(1) = arr(1) + 1
            arr(2) = arr(2) + 2
            arr(3) = arr(3) + 3
        end do
        !$omp end do
        !$omp end parallel
        if (arr(1) /= 20 .or. arr(2) /= 40 .or. arr(3) /= 60) error stop 12
    end subroutine test_worksharing_do_reduction

end program openmp_141
