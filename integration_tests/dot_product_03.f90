program dot_product_03
    use iso_fortran_env, only: int8, int16, int32, int64, real32, real64
    implicit none

    integer(int8) :: a1(2)
    integer(int16) :: a2(2)
    integer(int32) :: a4(2)
    integer(int64) :: b8(2)
    real(real32) :: r4(2)
    real(real64) :: r8(2)
    complex(real32) :: c4(2)
    complex(real64) :: c8(2)

    integer(int64), parameter :: p_i48 = dot_product([100000_int32, 100000_int32], [100000_int64, 100000_int64])
    integer(int64), parameter :: p_i84 = dot_product([100000_int64, 100000_int64], [100000_int32, 100000_int32])
    integer(int32), parameter :: p_i14 = dot_product([100_int8, 100_int8], [1000_int32, 1000_int32])
    real(real64), parameter :: p_r48 = dot_product([1.0_real32, 1.0_real32], [1.0e-10_real64, 1.0_real64])
    real(real64), parameter :: p_r84 = dot_product([1.0e-10_real64, 1.0_real64], [1.0_real32, 1.0_real32])
    complex(real64), parameter :: p_c48 = dot_product([(1.0_real32, 2.0_real32), (3.0_real32, 4.0_real32)], &
                                                      [(5.0_real64, 6.0_real64), (7.0_real64, 8.0_real64)])
    complex(real64), parameter :: p_c84 = dot_product([(5.0_real64, 6.0_real64), (7.0_real64, 8.0_real64)], &
                                                      [(1.0_real32, 2.0_real32), (3.0_real32, 4.0_real32)])
    complex(real64), parameter :: p_r8c4 = dot_product([1.0e-10_real64, 1.0_real64], &
                                                       [(1.0_real32, 2.0_real32), (1.0_real32, 0.0_real32)])
    complex(real64), parameter :: p_c4r8 = dot_product([(1.0_real32, 2.0_real32), (1.0_real32, 0.0_real32)], &
                                                       [1.0e-10_real64, 1.0_real64])
    real(real64), parameter :: p_empty_r48 = dot_product([real(real32) ::], [real(real64) ::])
    complex(real64), parameter :: p_empty_c48 = dot_product([complex(real32) ::], [complex(real64) ::])

    ! Compile-time parameter checks
    if (p_i48 /= 20000000000_int64) error stop 1
    if (p_i84 /= 20000000000_int64) error stop 2
    if (p_i14 /= 200000_int32) error stop 3
    if (abs(p_r48 - 1.0000000001_real64) > 1.0e-15_real64) error stop 4
    if (abs(p_r84 - 1.0000000001_real64) > 1.0e-15_real64) error stop 5
    if (abs(p_c48 - (70.0_real64, -8.0_real64)) > 1.0e-12_real64) error stop 6
    if (abs(p_c84 - (70.0_real64, 8.0_real64)) > 1.0e-12_real64) error stop 7
    if (abs(p_r8c4 - (1.0000000001_real64, 2.0e-10_real64)) > 1.0e-15_real64) error stop 8
    if (abs(p_c4r8 - (1.0000000001_real64, -2.0e-10_real64)) > 1.0e-15_real64) error stop 9
    if (p_empty_r48 /= 0.0_real64) error stop 10
    if (p_empty_c48 /= (0.0_real64, 0.0_real64)) error stop 11

    ! Runtime mixed integer kinds (no lower-kind overflow)
    a1 = [100_int8, 100_int8]
    a2 = [150_int16, 150_int16]
    a4 = [100000_int32, 100000_int32]
    b8 = [100000_int64, 100000_int64]

    if (kind(dot_product(a1, a2)) /= int16) error stop 12
    if (kind(dot_product(a2, a1)) /= int16) error stop 13
    if (dot_product(a1, a2) /= 30000_int16) error stop 14
    if (dot_product(a2, a1) /= 30000_int16) error stop 15

    if (kind(dot_product(a1, a4)) /= int32) error stop 16
    if (kind(dot_product(a4, a1)) /= int32) error stop 17
    if (dot_product(a1, a4) /= 20000000_int32) error stop 18
    if (dot_product(a4, a1) /= 20000000_int32) error stop 19

    if (kind(dot_product(a2, a4)) /= int32) error stop 20
    if (kind(dot_product(a4, a2)) /= int32) error stop 21
    if (dot_product(a2, a4) /= 30000000_int32) error stop 22
    if (dot_product(a4, a2) /= 30000000_int32) error stop 23

    if (kind(dot_product(a4, b8)) /= int64) error stop 24
    if (kind(dot_product(b8, a4)) /= int64) error stop 25
    if (dot_product(a4, b8) /= 20000000000_int64) error stop 26
    if (dot_product(b8, a4) /= 20000000000_int64) error stop 27

    if (kind(dot_product(a1, b8)) /= int64) error stop 28
    if (dot_product(a1, b8) /= 20000000_int64) error stop 29

    ! Runtime mixed real kinds (no precision loss)
    r4 = [1.0_real32, 1.0_real32]
    r8 = [1.0e-10_real64, 1.0_real64]

    if (kind(dot_product(r4, r8)) /= real64) error stop 30
    if (kind(dot_product(r8, r4)) /= real64) error stop 31
    if (abs(dot_product(r4, r8) - 1.0000000001_real64) > 1.0e-15_real64) error stop 32
    if (abs(dot_product(r8, r4) - 1.0000000001_real64) > 1.0e-15_real64) error stop 33

    ! Runtime mixed complex kinds (conjugation + precision)
    c4 = [(1.0_real32, 2.0_real32), (3.0_real32, 4.0_real32)]
    c8 = [(5.0_real64, 6.0_real64), (7.0_real64, 8.0_real64)]

    if (kind(dot_product(c4, c8)) /= real64) error stop 34
    if (kind(dot_product(c8, c4)) /= real64) error stop 35
    if (abs(dot_product(c4, c8) - (70.0_real64, -8.0_real64)) > 1.0e-12_real64) error stop 36
    if (abs(dot_product(c8, c4) - (70.0_real64, 8.0_real64)) > 1.0e-12_real64) error stop 37

    c4 = [(1.0_real32, 0.0_real32), (1.0_real32, 0.0_real32)]
    c8 = [(1.0e-10_real64, 2.0e-10_real64), (1.0_real64, 1.0_real64)]
    if (abs(dot_product(c4, c8) - (1.0000000001_real64, 1.0000000002_real64)) > 1.0e-15_real64) error stop 38
    if (abs(dot_product(c8, c4) - (1.0000000001_real64, -1.0000000002_real64)) > 1.0e-15_real64) error stop 39

    ! Runtime cross-category mixed kinds (Fortran Table 10.2)
    b8 = [1_int64, 2_int64]
    if (kind(dot_product(b8, r4)) /= real32) error stop 40
    if (kind(dot_product(r4, b8)) /= real32) error stop 41
    if (abs(dot_product(b8, r4) - 3.0_real32) > 1.0e-6_real32) error stop 42
    if (abs(dot_product(r4, b8) - 3.0_real32) > 1.0e-6_real32) error stop 43

    a4 = [1_int32, 1_int32]
    if (kind(dot_product(a4, r8)) /= real64) error stop 44
    if (kind(dot_product(r8, a4)) /= real64) error stop 45
    if (abs(dot_product(a4, r8) - 1.0000000001_real64) > 1.0e-15_real64) error stop 46
    if (abs(dot_product(r8, a4) - 1.0000000001_real64) > 1.0e-15_real64) error stop 47

    c4 = [(1.0_real32, 2.0_real32), (1.0_real32, 0.0_real32)]
    if (kind(dot_product(b8, c4)) /= real32) error stop 48
    if (kind(dot_product(c4, b8)) /= real32) error stop 49
    if (abs(dot_product(b8, c4) - (3.0_real32, 2.0_real32)) > 1.0e-6_real32) error stop 50
    if (abs(dot_product(c4, b8) - (3.0_real32, -2.0_real32)) > 1.0e-6_real32) error stop 51

    if (kind(dot_product(a4, c8)) /= real64) error stop 52
    if (kind(dot_product(c8, a4)) /= real64) error stop 53
    if (abs(dot_product(a4, c8) - (1.0000000001_real64, 1.0000000002_real64)) > 1.0e-15_real64) error stop 54
    if (abs(dot_product(c8, a4) - (1.0000000001_real64, -1.0000000002_real64)) > 1.0e-15_real64) error stop 55

    if (kind(dot_product(r8, c4)) /= real64) error stop 56
    if (kind(dot_product(c4, r8)) /= real64) error stop 57
    if (abs(dot_product(r8, c4) - (1.0000000001_real64, 2.0e-10_real64)) > 1.0e-15_real64) error stop 58
    if (abs(dot_product(c4, r8) - (1.0000000001_real64, -2.0e-10_real64)) > 1.0e-15_real64) error stop 59

    if (kind(dot_product(r4, c8)) /= real64) error stop 60
    if (kind(dot_product(c8, r4)) /= real64) error stop 61
    if (abs(dot_product(r4, c8) - (1.0000000001_real64, 1.0000000002_real64)) > 1.0e-15_real64) error stop 62
    if (abs(dot_product(c8, r4) - (1.0000000001_real64, -1.0000000002_real64)) > 1.0e-15_real64) error stop 63

    print *, "ok"
end program
