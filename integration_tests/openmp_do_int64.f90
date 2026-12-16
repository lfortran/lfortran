program openmp_do_int64
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none

    integer(int64) :: i64, j64, n64, s64
    integer(int32) :: j32
    integer(int16) :: i16
    integer(int8) :: i8
    integer :: step4

    n64 = 100_int64

    ! 1. Default partitioning with int64 loop variable and int64 bounds
    s64 = 0_int64
    !$omp parallel do reduction(+:s64)
    do i64 = 1_int64, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 5050_int64) error stop 1

    ! 2. Default partitioning with int64 loop var, default(none), int32 start
    s64 = 0_int64
    !$omp parallel do default(none) private(i64) shared(n64) reduction(+:s64)
    do i64 = 1, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 5050_int64) error stop 2

    ! 3. Scheduled loops (static, static with chunk, dynamic, guided, runtime)
    s64 = 0_int64
    !$omp parallel do schedule(static) reduction(+:s64)
    do i64 = 1_int64, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 5050_int64) error stop 3

    s64 = 0_int64
    !$omp parallel do schedule(static, 7) reduction(+:s64)
    do i64 = 1_int64, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 5050_int64) error stop 4

    s64 = 0_int64
    !$omp parallel do schedule(dynamic, 3) reduction(+:s64)
    do i64 = 1_int64, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 5050_int64) error stop 5

    s64 = 0_int64
    !$omp parallel do schedule(guided, 2) reduction(+:s64)
    do i64 = 1_int64, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 5050_int64) error stop 6

    s64 = 0_int64
    !$omp parallel do schedule(runtime) reduction(+:s64)
    do i64 = 1_int64, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 5050_int64) error stop 7

    ! 4. Mixed-kind step (int32 step with int64 loop var) — default and scheduled
    s64 = 0_int64
    step4 = 2
    !$omp parallel do reduction(+:s64)
    do i64 = 1, 10_int64, step4
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 25_int64) error stop 8

    s64 = 0_int64
    !$omp parallel default(none) private(i64) shared(n64) reduction(+:s64)
    !$omp do schedule(static)
    do i64 = 1, 10_int64, 2
        s64 = s64 + i64
    end do
    !$omp end do
    !$omp end parallel
    if (s64 /= 25_int64) error stop 9

    ! 5. Negative step (default and dynamic)
    ! Values: 20, 17, 14, 11, 8, 5, 2 -> sum = 77
    s64 = 0_int64
    !$omp parallel do reduction(+:s64)
    do i64 = 20_int64, 2_int64, -3
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 77_int64) error stop 10

    s64 = 0_int64
    !$omp parallel do schedule(dynamic, 2) reduction(+:s64)
    do i64 = 20_int64, 2_int64, -3_int64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= 77_int64) error stop 11

    ! 6. Zero-trip loops (positive and negative step)
    s64 = 0_int64
    !$omp parallel do reduction(+:s64)
    do i64 = 10_int64, 5_int64
        s64 = s64 + 1_int64
    end do
    !$omp end parallel do
    if (s64 /= 0_int64) error stop 12

    s64 = 0_int64
    !$omp parallel do schedule(static) reduction(+:s64)
    do i64 = 1_int64, 5_int64, -1_int64
        s64 = s64 + 1_int64
    end do
    !$omp end parallel do
    if (s64 /= 0_int64) error stop 13

    ! 7. int16 and int8 loop variables (including int8 trip count > 127)
    s64 = 0_int64
    !$omp parallel do reduction(+:s64)
    do i16 = 1_int16, 200_int16, 2_int16
        s64 = s64 + int(i16, int64)
    end do
    !$omp end parallel do
    if (s64 /= 10000_int64) error stop 14

    s64 = 0_int64
    !$omp parallel do num_threads(4) schedule(static, 5) reduction(+:s64)
    do i8 = -50_int8, 50_int8
        s64 = s64 + 1_int64
    end do
    !$omp end parallel do
    if (s64 /= 101_int64) error stop 15

    ! 8. collapse(2) with int64 and mixed int64/int32 and non-unit steps
    ! i64 in {1, 3, 5} (sum=9, count=3), j64 in {10, 8, 6, 4} (sum=28, count=4)
    ! sum of (i64 * 10 + j64) = 4*(9*10) + 3*28 = 360 + 84 = 444
    s64 = 0_int64
    !$omp parallel do collapse(2) reduction(+:s64)
    do i64 = 1_int64, 5_int64, 2_int64
        do j64 = 10_int64, 4_int64, -2_int64
            s64 = s64 + i64 * 10_int64 + j64
        end do
    end do
    !$omp end parallel do
    if (s64 /= 444_int64) error stop 16

    ! collapse(2) scheduled with mixed int64 outer and int32 inner
    s64 = 0_int64
    !$omp parallel do collapse(2) schedule(static, 3) reduction(+:s64)
    do i64 = 1_int64, 4_int64
        do j32 = 1_int32, 5_int32
            s64 = s64 + i64 * 10_int64 + int(j32, int64)
        end do
    end do
    !$omp end parallel do
    ! 5*(1+2+3+4)*10 + 4*(1+2+3+4+5) = 500 + 60 = 560
    if (s64 /= 560_int64) error stop 17

    print *, "ok"
end program openmp_do_int64
