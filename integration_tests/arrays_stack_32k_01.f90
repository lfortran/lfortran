program arrays_stack_32k_01
    use iso_fortran_env, only: dp => real64
    implicit none

    real(dp) :: acc_16k, acc_32k, acc_40k
    real(dp) :: expected_16k, expected_32k, expected_40k
    real(dp) :: val
    integer :: iter

    acc_16k = 0.0_dp
    acc_32k = 0.0_dp
    acc_40k = 0.0_dp

    do iter = 1, 100
        call work_16k(iter, val)
        acc_16k = acc_16k + val

        call work_32k(iter, val)
        acc_32k = acc_32k + val

        call work_40k(iter, val)
        acc_40k = acc_40k + val
    end do

    ! For work_N(iter): a(i) = real(iter + i, dp), sum = N * iter + N*(N+1)/2
    ! Summed over iter = 1..100: 100 * N * (N+1) / 2 + N * 100 * 101 / 2
    expected_16k = 100.0_dp * 2000.0_dp * 2001.0_dp / 2.0_dp + 2000.0_dp * 5050.0_dp
    expected_32k = 100.0_dp * 4096.0_dp * 4097.0_dp / 2.0_dp + 4096.0_dp * 5050.0_dp
    expected_40k = 100.0_dp * 5000.0_dp * 5001.0_dp / 2.0_dp + 5000.0_dp * 5050.0_dp

    if (abs(acc_16k - expected_16k) > 1.0e-6_dp) error stop 1
    if (abs(acc_32k - expected_32k) > 1.0e-6_dp) error stop 2
    if (abs(acc_40k - expected_40k) > 1.0e-6_dp) error stop 3

    print *, "ok"

contains

    subroutine work_16k(offset, total)
        integer, intent(in) :: offset
        real(dp), intent(out) :: total
        real(dp) :: a(2000) ! 16,000 bytes (<= 32 KB -> stack)
        integer :: i
        do i = 1, 2000
            a(i) = real(offset + i, dp)
        end do
        total = sum(a)
    end subroutine work_16k

    subroutine work_32k(offset, total)
        integer, intent(in) :: offset
        real(dp), intent(out) :: total
        real(dp) :: a(4096) ! 32,768 bytes (== 32 KB -> stack)
        integer :: i
        do i = 1, 4096
            a(i) = real(offset + i, dp)
        end do
        total = sum(a)
    end subroutine work_32k

    subroutine work_40k(offset, total)
        integer, intent(in) :: offset
        real(dp), intent(out) :: total
        real(dp) :: b(5000) ! 40,000 bytes (> 32 KB -> heap)
        integer :: i
        do i = 1, 5000
            b(i) = real(offset + i, dp)
        end do
        total = sum(b)
    end subroutine work_40k

end program arrays_stack_32k_01
