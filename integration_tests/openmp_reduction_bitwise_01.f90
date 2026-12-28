program openmp_reduction_bitwise_01
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none
    integer :: i, n, threads
    integer(int32) :: r_ior, r_ior_init, r_ior_noop
    integer(int32) :: r_iand, r_iand_init, r_iand_noop
    integer(int32) :: r_ieor, r_ieor_even, r_ieor_init
    integer(int64) :: differ, key(64), r64_iand, r64_ieor
    integer(int16) :: r16_ior, r16_iand, r16_ieor
    integer(int8)  :: r8_ior, r8_iand, r8_ieor
    integer(int32) :: arr_ior(4), arr_iand(4), arr_ieor(4)

    n = 64
    threads = 4

    ! ior reduction (int32): set bits 0..15 across iterations
    r_ior = 0
    !$omp parallel do default(none) shared(n) num_threads(threads) reduction(ior: r_ior)
    do i = 0, 15
        r_ior = ior(r_ior, ishft(1_int32, i))
    end do
    !$omp end parallel do
    if (r_ior /= 65535_int32) error stop 1

    ! ior reduction: preserves initial non-zero bits
    r_ior_init = ishft(1_int32, 20)
    !$omp parallel do num_threads(4) reduction(IOR: r_ior_init)
    do i = 0, 7
        r_ior_init = ior(r_ior_init, ishft(1_int32, i))
    end do
    !$omp end parallel do
    if (r_ior_init /= ior(ishft(1_int32, 20), 255_int32)) error stop 2

    ! ior reduction: no-op loop preserves initial value (identity = 0)
    r_ior_noop = 42_int32
    !$omp parallel do num_threads(4) reduction(ior: r_ior_noop)
    do i = 1, n
        if (i > n) r_ior_noop = ior(r_ior_noop, 1_int32)
    end do
    !$omp end parallel do
    if (r_ior_noop /= 42_int32) error stop 3

    ! iand reduction (int32): clear bits 2 and 5 from all-ones
    r_iand = -1_int32
    !$omp parallel do num_threads(4) reduction(iand: r_iand)
    do i = 1, n
        if (i == 10) r_iand = iand(r_iand, not(ishft(1_int32, 2)))
        if (i == 40) r_iand = iand(r_iand, not(ishft(1_int32, 5)))
    end do
    !$omp end parallel do
    if (r_iand /= iand(not(ishft(1_int32, 2)), not(ishft(1_int32, 5)))) error stop 4

    ! iand reduction: preserves initial zero bits (including sign bit cleared)
    r_iand_init = int(z'0000FFFF', int32)
    !$omp parallel do num_threads(4) reduction(IAND: r_iand_init)
    do i = 1, n
        if (i == 20) r_iand_init = iand(r_iand_init, not(ishft(1_int32, 3)))
    end do
    !$omp end parallel do
    if (r_iand_init /= iand(int(z'0000FFFF', int32), not(ishft(1_int32, 3)))) error stop 5

    ! iand reduction: no-op loop preserves initial value including sign bit (identity = -1)
    r_iand_noop = -1234567_int32
    !$omp parallel do num_threads(4) reduction(iand: r_iand_noop)
    do i = 1, n
        if (i > n) r_iand_noop = iand(r_iand_noop, 0_int32)
    end do
    !$omp end parallel do
    if (r_iand_noop /= -1234567_int32) error stop 6

    ! ieor reduction (int32): XOR of 1..63 (63 = 3 mod 4 -> XOR(1..63) = 0)
    r_ieor_even = 0_int32
    !$omp parallel do num_threads(4) reduction(ieor: r_ieor_even)
    do i = 1, 63
        r_ieor_even = ieor(r_ieor_even, i)
    end do
    !$omp end parallel do
    if (r_ieor_even /= 0_int32) error stop 7

    ! ieor reduction (int32): XOR of 1..64 (64 = 0 mod 4 -> XOR(1..64) = 64)
    r_ieor = 0_int32
    !$omp parallel do num_threads(4) reduction(IEOR: r_ieor)
    do i = 1, 64
        r_ieor = ieor(r_ieor, i)
    end do
    !$omp end parallel do
    if (r_ieor /= 64_int32) error stop 8

    ! ieor reduction: preserves initial value (identity = 0)
    r_ieor_init = 12345_int32
    !$omp parallel do num_threads(4) reduction(ieor: r_ieor_init)
    do i = 1, 63
        r_ieor_init = ieor(r_ieor_init, i)
    end do
    !$omp end parallel do
    if (r_ieor_init /= 12345_int32) error stop 9

    ! int64 reductions (including pattern from grizzly order_mod)
    do i = 1, n
        key(i) = ishft(1_int64, mod(i - 1, 48))
    end do
    differ = 0_int64
    !$omp parallel do reduction(ior: differ) num_threads(threads)
    do i = 1, n
        differ = ior(differ, ieor(key(i), key(1)))
    end do
    !$omp end parallel do
    if (differ /= (ishft(1_int64, 48) - 1_int64)) error stop 10

    r64_iand = -1_int64
    !$omp parallel do reduction(iand: r64_iand) num_threads(4)
    do i = 1, n
        if (i == 5)  r64_iand = iand(r64_iand, not(ishft(1_int64, 40)))
        if (i == 55) r64_iand = iand(r64_iand, not(ishft(1_int64, 62)))
    end do
    !$omp end parallel do
    if (r64_iand /= iand(not(ishft(1_int64, 40)), not(ishft(1_int64, 62)))) error stop 11

    r64_ieor = 0_int64
    !$omp parallel do reduction(ieor: r64_ieor) num_threads(4)
    do i = 1, 64
        r64_ieor = ieor(r64_ieor, int(i, int64))
    end do
    !$omp end parallel do
    if (r64_ieor /= 64_int64) error stop 12

    ! int16 and int8 reductions
    r16_ior = 0_int16
    r16_iand = -1_int16
    r16_ieor = 0_int16
    !$omp parallel do num_threads(4) reduction(ior: r16_ior) reduction(iand: r16_iand) reduction(ieor: r16_ieor)
    do i = 0, 11
        r16_ior = ior(r16_ior, ishft(1_int16, i))
        if (i == 3) r16_iand = iand(r16_iand, not(ishft(1_int16, 3)))
        r16_ieor = ieor(r16_ieor, int(i + 1, int16))
    end do
    !$omp end parallel do
    if (r16_ior /= 4095_int16) error stop 13
    if (r16_iand /= not(ishft(1_int16, 3))) error stop 14
    if (r16_ieor /= 12_int16) error stop 15

    r8_ior = 0_int8
    r8_iand = -1_int8
    r8_ieor = 0_int8
    !$omp parallel do num_threads(4) reduction(ior: r8_ior) reduction(iand: r8_iand) reduction(ieor: r8_ieor)
    do i = 0, 5
        r8_ior = ior(r8_ior, ishft(1_int8, i))
        if (i == 2) r8_iand = iand(r8_iand, not(ishft(1_int8, 2)))
        r8_ieor = ieor(r8_ieor, int(i + 1, int8))
    end do
    !$omp end parallel do
    if (r8_ior /= 63_int8) error stop 16
    if (r8_iand /= not(ishft(1_int8, 2))) error stop 17
    if (r8_ieor /= 7_int8) error stop 18

    ! Array bitwise reductions
    arr_ior = [1_int32, 0_int32, 8_int32, 0_int32]
    arr_iand = [-1_int32, -1_int32, 15_int32, -1_int32]
    arr_ieor = [0_int32, 5_int32, 0_int32, 0_int32]
    !$omp parallel do num_threads(4) reduction(ior: arr_ior) reduction(iand: arr_iand) reduction(ieor: arr_ieor)
    do i = 1, 16
        if (i == 1)  arr_ior(1) = ior(arr_ior(1), 2_int32)
        if (i == 12) arr_ior(4) = ior(arr_ior(4), 16_int32)
        if (i == 7)  arr_iand(2) = iand(arr_iand(2), not(4_int32))
        if (i == 9)  arr_iand(3) = iand(arr_iand(3), not(2_int32))
        arr_ieor(1) = ieor(arr_ieor(1), i)
        if (i <= 15) arr_ieor(2) = ieor(arr_ieor(2), i)
    end do
    !$omp end parallel do
    if (arr_ior(1) /= 3_int32 .or. arr_ior(2) /= 0_int32 .or. arr_ior(3) /= 8_int32 .or. arr_ior(4) /= 16_int32) error stop 19
    if (arr_iand(1) /= -1_int32 .or. arr_iand(2) /= not(4_int32) .or. arr_iand(3) /= 13_int32 .or. arr_iand(4) /= -1_int32) error stop 20
    if (arr_ieor(1) /= 16_int32 .or. arr_ieor(2) /= 5_int32 .or. arr_ieor(3) /= 0_int32 .or. arr_ieor(4) /= 0_int32) error stop 21

    ! Separate parallel + worksharing do
    r_ior = 0_int32
    !$omp parallel num_threads(4) shared(n)
    !$omp do reduction(ior: r_ior)
    do i = 0, 9
        r_ior = ior(r_ior, ishft(1_int32, i))
    end do
    !$omp end do
    !$omp end parallel
    if (r_ior /= 1023_int32) error stop 22

    print *, "ok"
end program
