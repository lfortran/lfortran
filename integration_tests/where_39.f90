program where_39
    implicit none
    call test_identical_section()
    call test_where_elsewhere_identical_section()
    call test_multi_stmt_where_mask_depends_on_target()
    call test_nested_where_identical_section()
    call test_overlapping_shifted_section()
    call test_reversed_stride_section()
    call test_strided_identical_section()
    call test_reduction_on_rhs()
    call test_elemental_and_bare_section()
    print *, "ok"
contains

    subroutine test_identical_section()
        integer, parameter :: n = 6, m = 4
        real(8) :: c(n, m), r1(n, m), r2(n, m), a
        integer :: i, j
        a = 0.5d0
        do j = 1, m
            do i = 1, n
                c(i, j) = dble(mod(i * j, 5) - 2)
                r1(i, j) = dble(i + 10 * j)
                r2(i, j) = r1(i, j)
            end do
        end do
        do j = 1, m
            where (c(:, j) > 0.0d0) r1(:, j) = r1(:, j) + a * c(:, j)
        end do
        do j = 1, m
            do i = 1, n
                if (c(i, j) > 0.0d0) r2(i, j) = r2(i, j) + a * c(i, j)
            end do
        end do
        if (any(abs(r1 - r2) > 1.0d-12)) error stop 1
    end subroutine

    subroutine test_where_elsewhere_identical_section()
        integer, parameter :: n = 6, m = 3
        real(8) :: r1(n, m), r2(n, m)
        integer :: i, j
        do j = 1, m
            do i = 1, n
                r1(i, j) = dble(i - 3) * dble(j)
                r2(i, j) = r1(i, j)
            end do
        end do
        do j = 1, m
            where (r1(:, j) > 0.0d0)
                r1(:, j) = r1(:, j) * 2.0d0 - 1.0d0
            elsewhere
                r1(:, j) = r1(:, j) + 5.0d0
            end where
        end do
        do j = 1, m
            do i = 1, n
                if (r2(i, j) > 0.0d0) then
                    r2(i, j) = r2(i, j) * 2.0d0 - 1.0d0
                else
                    r2(i, j) = r2(i, j) + 5.0d0
                end if
            end do
        end do
        if (any(abs(r1 - r2) > 1.0d-12)) error stop 2
    end subroutine

    subroutine test_multi_stmt_where_mask_depends_on_target()
        integer, parameter :: n = 6, m = 3
        real(8) :: r1(n, m), r2(n, m), s1(n, m), s2(n, m)
        integer :: i, j
        do j = 1, m
            do i = 1, n
                r1(i, j) = dble(i - 3)
                r2(i, j) = r1(i, j)
                s1(i, j) = 0.0d0
                s2(i, j) = 0.0d0
            end do
        end do
        do j = 1, m
            where (r1(:, j) > 0.0d0)
                r1(:, j) = -r1(:, j)
                s1(:, j) = r1(:, j) + 1.0d0
            elsewhere
                r1(:, j) = r1(:, j) + 10.0d0
                s1(:, j) = r1(:, j) * 2.0d0
            end where
        end do
        do j = 1, m
            do i = 1, n
                if (r2(i, j) > 0.0d0) then
                    r2(i, j) = -r2(i, j)
                    s2(i, j) = r2(i, j) + 1.0d0
                else
                    r2(i, j) = r2(i, j) + 10.0d0
                    s2(i, j) = r2(i, j) * 2.0d0
                end if
            end do
        end do
        if (any(abs(r1 - r2) > 1.0d-12)) error stop 3
        if (any(abs(s1 - s2) > 1.0d-12)) error stop 4
    end subroutine

    subroutine test_nested_where_identical_section()
        integer, parameter :: n = 6, m = 3
        real(8) :: c(n, m), r1(n, m), r2(n, m)
        integer :: i, j
        do j = 1, m
            do i = 1, n
                c(i, j) = dble(i - 2)
                r1(i, j) = dble(i * j - 6)
                r2(i, j) = r1(i, j)
            end do
        end do
        do j = 1, m
            where (c(:, j) > 0.0d0)
                r1(:, j) = r1(:, j) + 2.0d0
                where (r1(:, j) > 0.0d0)
                    r1(:, j) = r1(:, j) * 3.0d0
                end where
            end where
        end do
        do j = 1, m
            do i = 1, n
                if (c(i, j) > 0.0d0) then
                    r2(i, j) = r2(i, j) + 2.0d0
                    if (r2(i, j) > 0.0d0) then
                        r2(i, j) = r2(i, j) * 3.0d0
                    end if
                end if
            end do
        end do
        if (any(abs(r1 - r2) > 1.0d-12)) error stop 5
    end subroutine

    subroutine test_overlapping_shifted_section()
        integer, parameter :: n = 6
        real(8) :: r(n), expected(n)
        logical :: mask(n - 1)
        integer :: i
        do i = 1, n
            r(i) = dble(i * 10)
        end do
        mask = [.true., .true., .false., .true., .true.]
        expected = [10.0d0, 10.0d0, 20.0d0, 40.0d0, 40.0d0, 50.0d0]
        where (mask) r(2:n) = r(1:n-1)
        if (any(abs(r - expected) > 1.0d-12)) error stop 6
    end subroutine

    subroutine test_reversed_stride_section()
        integer, parameter :: n = 6
        real(8) :: r(n), expected(n)
        logical :: mask(n)
        integer :: i
        do i = 1, n
            r(i) = dble(i)
        end do
        mask = [.true., .false., .true., .true., .false., .true.]
        expected = [6.0d0, 2.0d0, 4.0d0, 3.0d0, 5.0d0, 1.0d0]
        where (mask) r(1:n) = r(n:1:-1)
        if (any(abs(r - expected) > 1.0d-12)) error stop 7
    end subroutine

    subroutine test_strided_identical_section()
        integer, parameter :: n = 8, m = 2
        real(8) :: r1(n, m), r2(n, m)
        logical :: mask(4)
        integer :: i, j, idx
        do j = 1, m
            do i = 1, n
                r1(i, j) = dble(i + 10 * j)
                r2(i, j) = r1(i, j)
            end do
        end do
        mask = [.true., .false., .true., .true.]
        do j = 1, m
            where (mask) r1(1:n:2, j) = r1(1:n:2, j) + 100.0d0
        end do
        do j = 1, m
            idx = 0
            do i = 1, n, 2
                idx = idx + 1
                if (mask(idx)) r2(i, j) = r2(i, j) + 100.0d0
            end do
        end do
        if (any(abs(r1 - r2) > 1.0d-12)) error stop 8
    end subroutine

    subroutine test_reduction_on_rhs()
        integer, parameter :: n = 5, m = 2
        real(8) :: c(n, m), r1(n, m), r2(n, m), s
        integer :: i, j
        do j = 1, m
            do i = 1, n
                c(i, j) = dble(mod(i + j, 3) - 1)
                r1(i, j) = dble(i * j)
                r2(i, j) = r1(i, j)
            end do
        end do
        do j = 1, m
            where (c(:, j) > 0.0d0) r1(:, j) = r1(:, j) + sum(r1(:, j))
        end do
        do j = 1, m
            s = sum(r2(:, j))
            do i = 1, n
                if (c(i, j) > 0.0d0) r2(i, j) = r2(i, j) + s
            end do
        end do
        if (any(abs(r1 - r2) > 1.0d-12)) error stop 9
    end subroutine

    subroutine test_elemental_and_bare_section()
        integer, parameter :: n = 5, m = 2
        real(8) :: c(n, m), r1(n, m), r2(n, m)
        integer :: i, j
        do j = 1, m
            do i = 1, n
                c(i, j) = dble(i - 3)
                r1(i, j) = dble(i - 4) * 2.0d0
                r2(i, j) = r1(i, j)
            end do
        end do
        do j = 1, m
            where (c(:, j) > 0.0d0) r1(:, j) = abs(r1(:, j)) + c(:, j)
            where (c(:, j) < 0.0d0) r1(:, j) = r1(:, j)
        end do
        do j = 1, m
            do i = 1, n
                if (c(i, j) > 0.0d0) r2(i, j) = abs(r2(i, j)) + c(i, j)
            end do
        end do
        if (any(abs(r1 - r2) > 1.0d-12)) error stop 10
    end subroutine

end program
