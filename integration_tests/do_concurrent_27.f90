module do_concurrent_27_mod
    implicit none
    integer, parameter :: dp = kind(1.0d0)

contains

    pure subroutine scale_and_shift(x, y, a, b)
        real(dp), intent(in) :: x(:)
        real(dp), intent(out) :: y(size(x))
        real(dp), intent(in) :: a, b
        integer :: i
        real(dp) :: tmp

        do concurrent (i = 1:size(x)) local(tmp)
            tmp = a * x(i)
            y(i) = tmp + b
        end do
    end subroutine scale_and_shift

    pure subroutine fill_grid_2d(nx, ny, grid)
        integer, intent(in) :: nx, ny
        integer, intent(out) :: grid(nx, ny)
        integer :: i, j, val

        do concurrent (i = 1:nx, j = 1:ny) local(val)
            val = i * 1000 + j
            grid(i, j) = val
        end do
    end subroutine fill_grid_2d

    pure subroutine strided_update(n, step, arr)
        integer, intent(in) :: n, step
        integer, intent(inout) :: arr(n)
        integer :: i

        do concurrent (i = 1:n:step)
            arr(i) = arr(i) + 10
        end do
    end subroutine strided_update

end module do_concurrent_27_mod

program do_concurrent_27
    use do_concurrent_27_mod
    implicit none
    integer, parameter :: n_small = 32
    integer, parameter :: n_large = 4096
    integer, parameter :: n_outer = 16
    integer, parameter :: n_inner_small = 64
    integer, parameter :: n_inner_large = 2048
    real(dp) :: xs(n_small), ys(n_small)
    real(dp) :: xl(n_large), yl(n_large)
    real(dp) :: mat_in(n_inner_small, n_outer), mat_out(n_inner_small, n_outer)
    real(dp) :: big_in(n_inner_large, 4), big_out(n_inner_large, 4)
    integer :: grid_small(6, 5), grid_large(40, 40)
    integer :: strided(20)
    integer :: i, j

    ! 1. Small do concurrent outside parallel region (serial fast path)
    do i = 1, n_small
        xs(i) = real(i, dp)
    end do
    call scale_and_shift(xs, ys, 2.5_dp, -1.0_dp)
    do i = 1, n_small
        if (abs(ys(i) - (2.5_dp * real(i, dp) - 1.0_dp)) > 1.0e-12_dp) error stop 1
    end do

    ! 2. Large do concurrent outside parallel region (parallel path)
    do i = 1, n_large
        xl(i) = real(i, dp) * 0.25_dp
    end do
    call scale_and_shift(xl, yl, 3.0_dp, 4.5_dp)
    do i = 1, n_large
        if (abs(yl(i) - (3.0_dp * xl(i) + 4.5_dp)) > 1.0e-12_dp) error stop 2
    end do

    ! 3. do concurrent called from inside !$omp parallel do (omp_in_parallel() fast path)
    do j = 1, n_outer
        do i = 1, n_inner_small
            mat_in(i, j) = real(i + 100 * j, dp)
        end do
    end do
    !$omp parallel do
    do j = 1, n_outer
        call scale_and_shift(mat_in(:, j), mat_out(:, j), 2.0_dp, real(j, dp))
    end do
    !$omp end parallel do
    do j = 1, n_outer
        do i = 1, n_inner_small
            if (abs(mat_out(i, j) - (2.0_dp * mat_in(i, j) + real(j, dp))) > 1.0e-12_dp) error stop 3
        end do
    end do

    ! Large inner do concurrent called from inside !$omp parallel do
    do j = 1, 4
        do i = 1, n_inner_large
            big_in(i, j) = real(i - j, dp)
        end do
    end do
    !$omp parallel do
    do j = 1, 4
        call scale_and_shift(big_in(:, j), big_out(:, j), -1.5_dp, 0.5_dp)
    end do
    !$omp end parallel do
    do j = 1, 4
        do i = 1, n_inner_large
            if (abs(big_out(i, j) - (-1.5_dp * big_in(i, j) + 0.5_dp)) > 1.0e-12_dp) error stop 4
        end do
    end do

    ! 4. Multi-dimensional do concurrent with local(...) (both small and large)
    call fill_grid_2d(6, 5, grid_small)
    do j = 1, 5
        do i = 1, 6
            if (grid_small(i, j) /= i * 1000 + j) error stop 5
        end do
    end do

    call fill_grid_2d(40, 40, grid_large)
    do j = 1, 40
        do i = 1, 40
            if (grid_large(i, j) /= i * 1000 + j) error stop 6
        end do
    end do

    ! 5. Non-unit stride and zero-trip loop
    strided = 1
    call strided_update(20, 3, strided)
    do i = 1, 20
        if (mod(i - 1, 3) == 0) then
            if (strided(i) /= 11) error stop 7
        else
            if (strided(i) /= 1) error stop 8
        end if
    end do

    call strided_update(0, 1, strided)
    if (strided(1) /= 11) error stop 9

    print *, "ok"
end program do_concurrent_27
