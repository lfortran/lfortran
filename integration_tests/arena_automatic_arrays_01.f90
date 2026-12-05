program arena_automatic_arrays_01
    implicit none
    integer :: i
    real(8) :: res, expected

    ! 1. Small and large (> 4 KB) fixed-size local arrays
    call test_fixed_size(res)
    if (abs(res - 500500.0d0) > 1.0d-9) error stop 1

    ! 2. Runtime-sized automatic arrays (1D, 2D, numeric & logical)
    call test_automatic(100, 20, res)
    if (abs(res - 2001000.0d0) > 1.0d-9) error stop 2

    ! 3. Zero-sized and negative-extent automatic arrays
    call test_zero_and_negative(0)
    call test_zero_and_negative(-5)

    ! 4. Recursive subroutine with automatic and large fixed-size arrays (LIFO check)
    call test_recursive(10, 500, res)
    expected = 0.0d0
    do i = 1, 10
        expected = expected + real(i, 8) * real(500 * 501 / 2, 8)
    end do
    if (abs(res - expected) > 1.0d-6) error stop 3

    ! 5. Huge automatic array exceeding the default 8 MB arena chunk
    call test_huge_overflow(1100000, res)
    if (abs(res - 5.5d5) > 1.0d-6) error stop 4

    ! 6. Automatic and fixed-size arrays inside a BLOCK inside a tight DO loop
    call test_block_in_loop(2000, 1000, res)
    if (abs(res - 2000.0d0 * 1000.0d0) > 1.0d-6) error stop 5

    ! 7. Early RETURN from a subroutine with automatic arrays
    call test_early_return(500, .true., res)
    if (abs(res - 42.0d0) > 1.0d-9) error stop 6
    call test_early_return(500, .false., res)
    if (abs(res - 125250.0d0) > 1.0d-9) error stop 7

    ! 8. EXIT and CYCLE out of a BLOCK with automatic arrays
    call test_block_exit_cycle(200, res)
    if (abs(res - 10.0d0) > 1.0d-9) error stop 8

    print *, "ok"

contains

    subroutine test_fixed_size(out_sum)
        real(8), intent(out) :: out_sum
        real(8) :: small_arr(16)
        real(8) :: large_arr(1000)
        integer :: k

        do k = 1, 16
            small_arr(k) = real(k, 8)
        end do
        do k = 1, 1000
            large_arr(k) = real(k, 8)
        end do
        if (abs(sum(small_arr) - 136.0d0) > 1.0d-9) error stop 11
        out_sum = sum(large_arr)
    end subroutine

    subroutine test_automatic(n, m, out_sum)
        integer, intent(in) :: n, m
        real(8), intent(out) :: out_sum
        real(8) :: a(n)
        real(8) :: b(n, m)
        integer :: idx(n)
        complex(8) :: c(n)
        logical :: mask(n)
        integer :: i, j

        do i = 1, n
            a(i) = real(i, 8)
            idx(i) = i
            c(i) = cmplx(real(i, 8), real(-i, 8), kind=8)
            mask(i) = (mod(i, 2) == 0)
        end do
        do j = 1, m
            do i = 1, n
                b(i, j) = real((j - 1) * n + i, 8)
            end do
        end do
        if (sum(idx) /= n * (n + 1) / 2) error stop 21
        if (abs(real(sum(c), 8) - sum(a)) > 1.0d-9) error stop 22
        if (count(mask) /= n / 2) error stop 23
        out_sum = sum(b)
    end subroutine

    subroutine test_zero_and_negative(n)
        integer, intent(in) :: n
        real(8) :: a(n)
        integer :: b(n, 3)
        if (size(a) /= 0) error stop 31
        if (size(b) /= 0) error stop 32
    end subroutine

    recursive subroutine test_recursive(depth, n, acc)
        integer, intent(in) :: depth, n
        real(8), intent(out) :: acc
        real(8) :: work(n)
        real(8) :: big_local(1000)
        real(8) :: child_acc
        integer :: i

        if (depth <= 0) then
            acc = 0.0d0
            return
        end if

        do i = 1, n
            work(i) = real(depth * i, 8)
        end do
        big_local = real(depth, 8)

        call test_recursive(depth - 1, n, child_acc)

        ! Verify our arena-allocated arrays were not clobbered by recursive call
        do i = 1, n
            if (abs(work(i) - real(depth * i, 8)) > 1.0d-9) error stop 41
        end do
        if (abs(big_local(1) - real(depth, 8)) > 1.0d-9) error stop 42
        if (abs(big_local(1000) - real(depth, 8)) > 1.0d-9) error stop 43

        acc = sum(work) + child_acc
    end subroutine

    subroutine test_huge_overflow(n, out_val)
        integer, intent(in) :: n
        real(8), intent(out) :: out_val
        real(8) :: huge_arr(n)
        integer :: i

        do i = 1, n
            huge_arr(i) = 0.5d0
        end do
        out_val = sum(huge_arr)
    end subroutine

    subroutine test_block_in_loop(iters, n, out_val)
        integer, intent(in) :: iters, n
        real(8), intent(out) :: out_val
        integer :: it, j

        out_val = 0.0d0
        do it = 1, iters
            block
                real(8) :: tmp(n)
                real(8) :: fixed_tmp(1000)
                do j = 1, n
                    tmp(j) = 1.0d0
                end do
                fixed_tmp(1) = tmp(1)
                fixed_tmp(1000) = tmp(n)
                out_val = out_val + sum(tmp) + (fixed_tmp(1) - fixed_tmp(1000))
            end block
        end do
    end subroutine

    subroutine test_early_return(n, do_early, out_val)
        integer, intent(in) :: n
        logical, intent(in) :: do_early
        real(8), intent(out) :: out_val
        real(8) :: a(n)
        integer :: i

        a(1) = 42.0d0
        if (do_early) then
            out_val = a(1)
            return
        end if
        do i = 1, n
            a(i) = real(i, 8)
        end do
        out_val = sum(a)
    end subroutine

    subroutine test_block_exit_cycle(n, out_val)
        integer, intent(in) :: n
        real(8), intent(out) :: out_val
        integer :: k

        out_val = 0.0d0
        do k = 1, 20
            block
                real(8) :: buf(n)
                buf = 1.0d0
                if (mod(k, 2) == 0) cycle
                if (k > 19) exit
                out_val = out_val + buf(1)
            end block
        end do
    end subroutine

end program
