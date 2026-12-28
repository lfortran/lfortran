! Test mvbits and ibits boundary cases: len = 0 (including frompos/topos = bit_size)
! and full-width len = bit_size for both 32-bit and 64-bit integers.
program mvbits_01
    use iso_fortran_env, only: int32, int64
    implicit none

    integer(int32) :: a32, b32
    integer(int64) :: a64, b64
    integer :: len0, pos0, pos32, pos64, len32, len64

    len0 = 0
    pos0 = 0
    pos32 = 32
    pos64 = 64
    len32 = 32
    len64 = 64

    ! 32-bit mvbits with len = 0 must leave destination unchanged
    a32 = 123_int32
    b32 = 456_int32
    call mvbits(a32, pos0, len0, b32, pos0)
    if (b32 /= 456_int32) error stop 1
    call mvbits(a32, pos0, len0, b32, pos32)
    if (b32 /= 456_int32) error stop 2
    call mvbits(a32, pos32, len0, b32, pos0)
    if (b32 /= 456_int32) error stop 3
    call mvbits(a32, pos32, len0, b32, pos32)
    if (b32 /= 456_int32) error stop 4

    ! 32-bit mvbits full-width copy
    a32 = -123456789_int32
    b32 = 456_int32
    call mvbits(a32, pos0, len32, b32, pos0)
    if (b32 /= a32) error stop 5

    ! 32-bit mvbits normal partial move
    a32 = 15_int32
    b32 = 0_int32
    call mvbits(a32, 0, 4, b32, 4)
    if (b32 /= 240_int32) error stop 6

    ! 64-bit mvbits with len = 0 must leave destination unchanged
    a64 = 1234567890123_int64
    b64 = 9876543210987_int64
    call mvbits(a64, pos0, len0, b64, pos0)
    if (b64 /= 9876543210987_int64) error stop 7
    call mvbits(a64, pos0, len0, b64, pos64)
    if (b64 /= 9876543210987_int64) error stop 8
    call mvbits(a64, pos64, len0, b64, pos0)
    if (b64 /= 9876543210987_int64) error stop 9
    call mvbits(a64, pos64, len0, b64, pos64)
    if (b64 /= 9876543210987_int64) error stop 10

    ! 64-bit mvbits full-width copy
    a64 = -987654321012345_int64
    b64 = 42_int64
    call mvbits(a64, pos0, len64, b64, pos0)
    if (b64 /= a64) error stop 11

    ! 64-bit mvbits normal partial move
    a64 = 255_int64
    b64 = 0_int64
    call mvbits(a64, 0, 8, b64, 56)
    if (b64 /= shiftl(255_int64, 56)) error stop 12

    ! 32-bit and 64-bit ibits with len = 0 and len = bit_size
    if (ibits(123_int32, pos0, len0) /= 0_int32) error stop 13
    if (ibits(123_int32, pos32, len0) /= 0_int32) error stop 14
    if (ibits(-123456789_int32, pos0, len32) /= -123456789_int32) error stop 15
    if (ibits(123_int64, pos0, len0) /= 0_int64) error stop 16
    if (ibits(123_int64, pos64, len0) /= 0_int64) error stop 17
    if (ibits(-987654321012345_int64, pos0, len64) /= -987654321012345_int64) error stop 18

    print *, "ok"
end program mvbits_01
