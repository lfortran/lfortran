program arrays_disjoint_section_01
    implicit none
    integer, parameter :: dp = kind(0.0d0)

    call test_disjoint_and_overlapping()
    call test_multiple_rhs_sections()
    call test_non_unit_stride()
    call test_empty_slices()
    call test_assumed_shape_and_bounds()

contains

    subroutine axpy_slice(K, a, b, d, e, c)
        real(dp), intent(inout) :: K(:)
        integer, intent(in) :: a, b, d, e
        real(dp), intent(in) :: c
        K(a:b) = K(a:b) + c * K(d:e)
    end subroutine

    subroutine copy_slice(K, a, b, d, e)
        real(dp), intent(inout) :: K(:)
        integer, intent(in) :: a, b, d, e
        K(a:b) = K(d:e)
    end subroutine

    subroutine check_close(actual, expected, n)
        integer, intent(in) :: n
        real(dp), intent(in) :: actual(n), expected(n)
        integer :: i
        do i = 1, n
            if (abs(actual(i) - expected(i)) > 1.0d-12) then
                error stop 1
            end if
        end do
    end subroutine

    subroutine test_disjoint_and_overlapping()
        real(dp) :: K(12), expected(12)
        integer :: i

        ! 1. Disjoint: a > e (K(7:10) = K(7:10) + 2.5 * K(1:4))
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 0, 3
            expected(7 + i) = expected(7 + i) + 2.5_dp * K(1 + i)
        end do
        call axpy_slice(K, 7, 10, 1, 4, 2.5_dp)
        call check_close(K, expected, 12)

        ! 2. Disjoint: b < d (K(1:4) = K(1:4) + 3.0 * K(9:12))
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 0, 3
            expected(1 + i) = expected(1 + i) + 3.0_dp * K(9 + i)
        end do
        call axpy_slice(K, 1, 4, 9, 12, 3.0_dp)
        call check_close(K, expected, 12)

        ! 3. Disjoint direct copy: K(7:10) = K(1:4)
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        expected(7:10) = [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp]
        call copy_slice(K, 7, 10, 1, 4)
        call check_close(K, expected, 12)

        ! 4. Overlapping forward: K(2:6) = K(2:6) + 2.0 * K(1:5)
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 0, 4
            expected(2 + i) = K(2 + i) + 2.0_dp * K(1 + i)
        end do
        call axpy_slice(K, 2, 6, 1, 5, 2.0_dp)
        call check_close(K, expected, 12)

        ! 5. Overlapping backward: K(1:5) = K(1:5) + 2.0 * K(2:6)
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 0, 4
            expected(1 + i) = K(1 + i) + 2.0_dp * K(2 + i)
        end do
        call axpy_slice(K, 1, 5, 2, 6, 2.0_dp)
        call check_close(K, expected, 12)

        ! 6. Overlapping direct copy both directions
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        expected(2:6) = [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp]
        call copy_slice(K, 2, 6, 1, 5)
        call check_close(K, expected, 12)

        K = [(real(i, dp), i = 1, 12)]
        expected = K
        expected(1:5) = [2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp]
        call copy_slice(K, 1, 5, 2, 6)
        call check_close(K, expected, 12)

        ! 7. Compile-time constant bounds (both disjoint and overlapping)
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 0, 4
            expected(2 + i) = K(2 + i) + 2.0_dp * K(1 + i)
        end do
        K(2:6) = K(2:6) + 2.0_dp * K(1:5)
        call check_close(K, expected, 12)

        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 0, 4
            expected(1 + i) = K(1 + i) + 2.0_dp * K(2 + i)
        end do
        K(1:5) = K(1:5) + 2.0_dp * K(2:6)
        call check_close(K, expected, 12)
    end subroutine

    subroutine combine_two_slices(K, a, b, d1, e1, d2, e2)
        real(dp), intent(inout) :: K(:)
        integer, intent(in) :: a, b, d1, e1, d2, e2
        K(a:b) = K(a:b) + K(d1:e1) + 2.0_dp * K(d2:e2)
    end subroutine

    subroutine test_multiple_rhs_sections()
        real(dp) :: K(12), expected(12)
        integer :: i

        ! Both RHS sections disjoint from target
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 0, 3
            expected(1 + i) = K(1 + i) + K(5 + i) + 2.0_dp * K(9 + i)
        end do
        call combine_two_slices(K, 1, 4, 5, 8, 9, 12)
        call check_close(K, expected, 12)

        ! One RHS section overlapping, one disjoint
        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 0, 3
            expected(3 + i) = K(3 + i) + K(1 + i) + 2.0_dp * K(9 + i)
        end do
        call combine_two_slices(K, 3, 6, 1, 4, 9, 12)
        call check_close(K, expected, 12)
    end subroutine

    subroutine test_non_unit_stride()
        real(dp) :: K(12), expected(12)
        integer :: i

        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 1, 9, 2
            expected(i) = K(i) + K(i + 1)
        end do
        K(1:9:2) = K(1:9:2) + K(2:10:2)
        call check_close(K, expected, 12)

        K = [(real(i, dp), i = 1, 12)]
        expected = K
        do i = 1, 9, 2
            expected(i) = K(i + 2)
        end do
        K(1:9:2) = K(3:11:2)
        call check_close(K, expected, 12)
    end subroutine

    subroutine test_empty_slices()
        real(dp) :: K(8), expected(8)
        integer :: i

        K = [(real(i, dp), i = 1, 8)]
        expected = K
        call axpy_slice(K, 5, 4, 2, 1, 3.0_dp)
        call check_close(K, expected, 8)
    end subroutine

    subroutine test_assumed_shape_and_bounds()
        real(dp) :: A(20), expected_a(20)
        real(dp) :: B(-5:10), expected_b(-5:10)
        integer :: i

        ! Strided assumed-shape actual argument
        A = [(real(i, dp), i = 1, 20)]
        expected_a = A
        do i = 0, 3
            expected_a(1 + 2 * (5 + i)) = A(1 + 2 * (5 + i)) + 0.5_dp * A(1 + 2 * i)
        end do
        call axpy_slice(A(1:20:2), 6, 9, 1, 4, 0.5_dp)
        call check_close(A, expected_a, 20)

        ! Non-default lower bound array
        do i = -5, 10
            B(i) = real(i, dp)
        end do
        expected_b = B
        do i = 0, 4
            expected_b(2 + i) = B(2 + i) + 4.0_dp * B(-5 + i)
        end do
        B(2:6) = B(2:6) + 4.0_dp * B(-5:-1)
        do i = -5, 10
            if (abs(B(i) - expected_b(i)) > 1.0d-12) error stop 2
        end do
    end subroutine

end program
