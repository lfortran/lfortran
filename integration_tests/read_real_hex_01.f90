program read_real_hex_01
    use, intrinsic :: iso_fortran_env, only: real32, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
    implicit none

    integer :: ios, u
    real(real32) :: x4, a4(2)
    real(real64) :: x8, a8(2)
    complex(real32) :: z4, za4(2)
    complex(real64) :: z8, za8(2)
    character(len=32) :: s

    ! --- List-directed internal reads: C99 hex floats must be rejected ---
    call check_reject_r4("0x10", 1)
    call check_reject_r4("0X10", 2)
    call check_reject_r4("+0x10", 3)
    call check_reject_r4("-0x10", 4)
    call check_reject_r4("0x1.8p+1", 5)
    call check_reject_r4("0x0", 6)
    call check_reject_r4("  0x10  ", 7)

    call check_reject_r8("0x10", 11)
    call check_reject_r8("0X10", 12)
    call check_reject_r8("+0x10", 13)
    call check_reject_r8("-0x10", 14)
    call check_reject_r8("0x1.8p+1", 15)
    call check_reject_r8("0x0", 16)
    call check_reject_r8("  0x10  ", 17)

    ! --- List-directed internal array reads: hex floats must be rejected ---
    s = "1.0 0x10"
    a4 = -1.0_real32
    read(s, *, iostat=ios) a4
    if (ios <= 0) error stop 21
    if (a4(1) /= 1.0_real32 .or. a4(2) /= -1.0_real32) error stop 22

    s = "1.0 -0X1p2"
    a8 = -1.0_real64
    read(s, *, iostat=ios) a8
    if (ios <= 0) error stop 23
    if (a8(1) /= 1.0_real64 .or. a8(2) /= -1.0_real64) error stop 24

    ! --- List-directed external file reads: hex floats must be rejected ---
    open(newunit=u, file="read_real_hex_01_data.txt", status="replace")
    write(u, '(A)') "0x10"
    write(u, '(A)') "-0X1p2"
    write(u, '(A)') "(0x10, 1.0)"
    write(u, '(A)') "(1.0, 0x10)"
    write(u, '(A)') "1.0 0x10"
    write(u, '(A)') "1.0 -0X1p2"
    write(u, '(A)') "(1.5d1, -2.5e-1)"
    write(u, '(A)') "1.5d2"
    rewind(u)

    x4 = -1.0_real32
    read(u, *, iostat=ios) x4
    if (ios <= 0) error stop 31
    if (x4 /= -1.0_real32) error stop 32

    x8 = -1.0_real64
    read(u, *, iostat=ios) x8
    if (ios <= 0) error stop 33
    if (x8 /= -1.0_real64) error stop 34

    z4 = (-1.0_real32, -2.0_real32)
    read(u, *, iostat=ios) z4
    if (ios <= 0) error stop 35

    z8 = (-1.0_real64, -2.0_real64)
    read(u, *, iostat=ios) z8
    if (ios <= 0) error stop 36

    z4 = (-1.0_real32, -2.0_real32)
    read(u, *, iostat=ios) z4
    if (ios <= 0) error stop 37
    if (z4 /= (-1.0_real32, -2.0_real32)) error stop 38

    z8 = (-1.0_real64, -2.0_real64)
    read(u, *, iostat=ios) z8
    if (ios <= 0) error stop 39
    if (z8 /= (-1.0_real64, -2.0_real64)) error stop 40

    z8 = (-1.0_real64, -2.0_real64)
    read(u, *, iostat=ios) z8
    if (ios /= 0) error stop 91
    if (abs(real(z8) - 15.0_real64) > 1.0e-12_real64 .or. &
        abs(aimag(z8) + 0.25_real64) > 1.0e-12_real64) error stop 92

    x8 = -1.0_real64
    read(u, *, iostat=ios) x8
    if (ios /= 0 .or. abs(x8 - 150.0_real64) > 1.0e-12_real64) error stop 93
    close(u, status="delete")

    ! --- List-directed internal complex reads: hex floats must be rejected ---
    s = "(0x10, 1.0)"
    read(s, *, iostat=ios) z4
    if (ios <= 0) error stop 41

    s = "(1.0, 0x10)"
    read(s, *, iostat=ios) z4
    if (ios <= 0) error stop 42

    s = "(0x10, 1.0)"
    read(s, *, iostat=ios) z8
    if (ios <= 0) error stop 43

    s = "(1.0, 0X1p2)"
    read(s, *, iostat=ios) z8
    if (ios <= 0) error stop 44

    s = "(1.0, 2.0) (0x10, 4.0)"
    read(s, *, iostat=ios) za4
    if (ios <= 0) error stop 45

    s = "(1.0, 2.0) (3.0, 0x10)"
    read(s, *, iostat=ios) za8
    if (ios <= 0) error stop 46

    ! --- Formatted internal reads: hex floats must be rejected ---
    s = "0x10"
    x4 = -1.0_real32
    read(s, '(F4.0)', iostat=ios) x4
    if (ios <= 0) error stop 51
    if (x4 /= -1.0_real32) error stop 52

    x8 = -1.0_real64
    read(s, '(F4.0)', iostat=ios) x8
    if (ios <= 0) error stop 53
    if (x8 /= -1.0_real64) error stop 54

    ! --- Valid Fortran real inputs must continue to succeed ---
    call check_valid_r4("1.5e2", 150.0_real32, 61)
    call check_valid_r4("1.5d2", 150.0_real32, 62)
    call check_valid_r4("1.5D-2", 0.015_real32, 63)
    call check_valid_r4("1.-3", 1.0e-3_real32, 64)
    call check_valid_r4("1+2", 100.0_real32, 65)
    call check_valid_r4(".5", 0.5_real32, 66)
    call check_valid_r4("5.", 5.0_real32, 67)
    call check_valid_r4("0", 0.0_real32, 68)
    call check_valid_r4("0.0", 0.0_real32, 69)
    call check_valid_r4("0e0", 0.0_real32, 70)
    call check_valid_r4("0d0", 0.0_real32, 71)
    call check_valid_r4("1.0q2", 100.0_real32, 72)

    call check_valid_r8("1.5d-2", 0.015_real64, 73)
    call check_valid_r8("1.-3", 1.0e-3_real64, 74)

    ! --- Special IEEE values (inf, infinity, nan) must remain accepted ---
    s = "inf"
    read(s, *, iostat=ios) x4
    if (ios /= 0 .or. ieee_is_finite(x4) .or. x4 < 0.0_real32) error stop 81

    s = "-infinity"
    read(s, *, iostat=ios) x8
    if (ios /= 0 .or. ieee_is_finite(x8) .or. x8 > 0.0_real64) error stop 82

    s = "NaN"
    read(s, *, iostat=ios) x4
    if (ios /= 0 .or. .not. ieee_is_nan(x4)) error stop 83

    s = "nan(123)"
    read(s, *, iostat=ios) x8
    if (ios /= 0 .or. .not. ieee_is_nan(x8)) error stop 84

    print *, "ok"

contains

    subroutine check_reject_r4(inp, code)
        character(len=*), intent(in) :: inp
        integer, intent(in) :: code
        real(real32) :: v
        integer :: st
        v = -1.0_real32
        read(inp, *, iostat=st) v
        if (st <= 0) error stop code
        if (v /= -1.0_real32) error stop code
    end subroutine

    subroutine check_reject_r8(inp, code)
        character(len=*), intent(in) :: inp
        integer, intent(in) :: code
        real(real64) :: v
        integer :: st
        v = -1.0_real64
        read(inp, *, iostat=st) v
        if (st <= 0) error stop code
        if (v /= -1.0_real64) error stop code
    end subroutine

    subroutine check_valid_r4(inp, expected, code)
        character(len=*), intent(in) :: inp
        real(real32), intent(in) :: expected
        integer, intent(in) :: code
        real(real32) :: v
        integer :: st
        read(inp, *, iostat=st) v
        if (st /= 0) error stop code
        if (abs(v - expected) > 1.0e-5_real32 * max(1.0_real32, abs(expected))) error stop code
    end subroutine

    subroutine check_valid_r8(inp, expected, code)
        character(len=*), intent(in) :: inp
        real(real64), intent(in) :: expected
        integer, intent(in) :: code
        real(real64) :: v
        integer :: st
        read(inp, *, iostat=st) v
        if (st /= 0) error stop code
        if (abs(v - expected) > 1.0e-12_real64 * max(1.0_real64, abs(expected))) error stop code
    end subroutine

end program read_real_hex_01
