program openmp_atomic_lockfree_01
    use iso_fortran_env, only: sp => real32, dp => real64, i32 => int32, i64 => int64
    implicit none

    integer, parameter :: n = 4000, nbuckets = 16
    integer(i32) :: i, k, idx
    integer(i32) :: sum_i32, diff_i32, prod_i32, comm_i32, noncomm_i32
    integer(i64) :: sum_i64, diff_i64, prod_i64
    real(sp) :: sum_r4, diff_r4, prod_r4
    real(dp) :: sum_r8, diff_r8, prod_r8, div_r8, comm_r8
    integer(i32) :: arr_i32(nbuckets)
    integer(i64) :: arr_i64(nbuckets)
    real(sp) :: arr_r4(nbuckets)
    real(dp) :: f(3, nbuckets)

    integer(i32) :: r_i32, w_i32
    integer(i64) :: r_i64, w_i64
    real(sp) :: r_r4, w_r4
    real(dp) :: r_r8, w_r8
    logical :: r_log, w_log

    ! 1. Concurrent scalar updates (integer(4), integer(8), real(4), real(8))
    sum_i32 = 0_i32
    diff_i32 = 10000_i32
    comm_i32 = 0_i32
    sum_i64 = 0_i64
    diff_i64 = 100000_i64
    sum_r4 = 0.0_sp
    diff_r4 = 2000.0_sp
    sum_r8 = 0.0_dp
    diff_r8 = 2000.0_dp
    comm_r8 = 0.0_dp

!$omp parallel do num_threads(4) default(none) &
!$omp& shared(sum_i32, diff_i32, comm_i32, sum_i64, diff_i64, &
!$omp&        sum_r4, diff_r4, sum_r8, diff_r8, comm_r8) private(i)
    do i = 1, n
!$omp atomic
        sum_i32 = sum_i32 + 3_i32
!$omp atomic
        diff_i32 = diff_i32 - 2_i32
!$omp atomic
        comm_i32 = 1_i32 + comm_i32
!$omp atomic
        sum_i64 = sum_i64 + 5_i64
!$omp atomic
        diff_i64 = diff_i64 - 3_i64
!$omp atomic
        sum_r4 = sum_r4 + 0.25_sp
!$omp atomic
        diff_r4 = diff_r4 - 0.5_sp
!$omp atomic
        sum_r8 = sum_r8 + 0.125_dp
!$omp atomic
        diff_r8 = diff_r8 - 0.25_dp
!$omp atomic
        comm_r8 = 0.5_dp + comm_r8
    end do
!$omp end parallel do

    if (sum_i32 /= 3_i32 * n) error stop 1
    if (diff_i32 /= 10000_i32 - 2_i32 * n) error stop 2
    if (comm_i32 /= n) error stop 3
    if (sum_i64 /= 5_i64 * int(n, i64)) error stop 4
    if (diff_i64 /= 100000_i64 - 3_i64 * int(n, i64)) error stop 5
    if (sum_r4 /= 1000.0_sp) error stop 6
    if (diff_r4 /= 0.0_sp) error stop 7
    if (sum_r8 /= 500.0_dp) error stop 8
    if (diff_r8 /= 1000.0_dp) error stop 9
    if (comm_r8 /= 2000.0_dp) error stop 10

    ! 2. Concurrent multiplicative / divisive updates (power-of-two exact)
    prod_i32 = 1_i32
    prod_i64 = 1_i64
    prod_r4 = 1.0_sp
    prod_r8 = 1.0_dp
    div_r8 = 1024.0_dp

!$omp parallel do num_threads(4) default(none) &
!$omp& shared(prod_i32, prod_i64, prod_r4, prod_r8, div_r8) private(i)
    do i = 1, 10
!$omp atomic
        prod_i32 = prod_i32 * 2_i32
!$omp atomic
        prod_i64 = prod_i64 * 2_i64
!$omp atomic
        prod_r4 = prod_r4 * 2.0_sp
!$omp atomic
        prod_r8 = prod_r8 * 2.0_dp
!$omp atomic
        div_r8 = div_r8 / 2.0_dp
    end do
!$omp end parallel do

    if (prod_i32 /= 1024_i32) error stop 11
    if (prod_i64 /= 1024_i64) error stop 12
    if (prod_r4 /= 1024.0_sp) error stop 13
    if (prod_r8 /= 1024.0_dp) error stop 14
    if (div_r8 /= 1.0_dp) error stop 15

    ! 3. Non-commutative reversed-operand update: x = expr - x
    noncomm_i32 = 10_i32
!$omp parallel num_threads(1) shared(noncomm_i32)
!$omp atomic
    noncomm_i32 = 30_i32 - noncomm_i32
!$omp end parallel
    if (noncomm_i32 /= 20_i32) error stop 16

    ! 4. Concurrent array element updates (1D and 2D with expression indices)
    arr_i32 = 0_i32
    arr_i64 = 0_i64
    arr_r4 = 0.0_sp
    f = 0.0_dp

!$omp parallel do num_threads(4) default(none) &
!$omp& shared(arr_i32, arr_i64, arr_r4, f) private(i, k, idx)
    do i = 1, n
        idx = mod(i - 1, nbuckets) + 1
!$omp atomic
        arr_i32(mod(i - 1, nbuckets) + 1) = arr_i32(mod(i - 1, nbuckets) + 1) + 1_i32
!$omp atomic
        arr_i64(idx) = arr_i64(idx) + 2_i64
!$omp atomic
        arr_r4(idx) = arr_r4(idx) + 0.5_sp
        do k = 1, 3
!$omp atomic
            f(k, idx) = f(k, idx) + 0.25_dp * real(k, dp)
!$omp atomic
            f(k, nbuckets - idx + 1) = f(k, nbuckets - idx + 1) - 0.125_dp * real(k, dp)
        end do
    end do
!$omp end parallel do

    if (any(arr_i32 /= n / nbuckets)) error stop 17
    if (any(arr_i64 /= 2_i64 * int(n / nbuckets, i64))) error stop 18
    if (any(arr_r4 /= 0.5_sp * real(n / nbuckets, sp))) error stop 19
    do k = 1, 3
        if (any(f(k, :) /= 0.125_dp * real(k, dp) * real(n / nbuckets, dp))) error stop 20
    end do

    ! 5. Atomic read and write for integer(4/8), real(4/8), logical(4)
    w_i32 = 0_i32; r_i32 = 0_i32
    w_i64 = 0_i64; r_i64 = 0_i64
    w_r4 = 0.0_sp; r_r4 = 0.0_sp
    w_r8 = 0.0_dp; r_r8 = 0.0_dp
    w_log = .false.; r_log = .false.

!$omp parallel num_threads(4) default(none) &
!$omp& shared(w_i32, r_i32, w_i64, r_i64, w_r4, r_r4, w_r8, r_r8, w_log, r_log)
!$omp atomic write
    w_i32 = 12345_i32
!$omp atomic write
    w_i64 = 9876543210_i64
!$omp atomic write
    w_r4 = 3.25_sp
!$omp atomic write
    w_r8 = 6.75_dp
!$omp atomic write
    w_log = .true.
!$omp barrier
!$omp atomic read
    r_i32 = w_i32
!$omp atomic read
    r_i64 = w_i64
!$omp atomic read
    r_r4 = w_r4
!$omp atomic read
    r_r8 = w_r8
!$omp atomic read
    r_log = w_log
!$omp end parallel

    if (r_i32 /= 12345_i32) error stop 21
    if (r_i64 /= 9876543210_i64) error stop 22
    if (r_r4 /= 3.25_sp) error stop 23
    if (r_r8 /= 6.75_dp) error stop 24
    if (.not. r_log) error stop 25

    print *, "ok"
end program openmp_atomic_lockfree_01
