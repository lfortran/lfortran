program intrinsics_popcnt_01
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none

    ! Compile-time parameter checks across all standard integer kinds
    integer, parameter :: p8_zero  = popcnt(0_int8)
    integer, parameter :: p8_one   = popcnt(1_int8)
    integer, parameter :: p8_neg1  = popcnt(-1_int8)
    integer, parameter :: p8_huge  = popcnt(huge(0_int8))
    integer, parameter :: p8_min   = popcnt(-huge(0_int8) - 1_int8)

    integer, parameter :: p16_zero = popcnt(0_int16)
    integer, parameter :: p16_neg1 = popcnt(-1_int16)
    integer, parameter :: p16_huge = popcnt(huge(0_int16))
    integer, parameter :: p16_min  = popcnt(-huge(0_int16) - 1_int16)

    integer, parameter :: p32_zero = popcnt(0_int32)
    integer, parameter :: p32_neg1 = popcnt(-1_int32)
    integer, parameter :: p32_huge = popcnt(huge(0_int32))
    integer, parameter :: p32_min  = popcnt(-huge(0_int32) - 1_int32)

    integer, parameter :: p64_zero = popcnt(0_int64)
    integer, parameter :: p64_neg1 = popcnt(-1_int64)
    integer, parameter :: p64_huge = popcnt(huge(0_int64))
    integer, parameter :: p64_min  = popcnt(-huge(0_int64) - 1_int64)

    integer(int8)  :: v8
    integer(int16) :: v16
    integer(int32) :: v32
    integer(int64) :: v64
    integer(int8)  :: a8(5)
    integer(int16) :: a16(5)
    integer(int32) :: a32(5)
    integer(int64) :: a64(5)
    integer :: r(5), i, total

    if (p8_zero /= 0) error stop 1
    if (p8_one  /= 1) error stop 2
    if (p8_neg1 /= 8) error stop 3
    if (p8_huge /= 7) error stop 4
    if (p8_min  /= 1) error stop 5

    if (p16_zero /= 0)  error stop 6
    if (p16_neg1 /= 16) error stop 7
    if (p16_huge /= 15) error stop 8
    if (p16_min  /= 1)  error stop 9

    if (p32_zero /= 0)  error stop 10
    if (p32_neg1 /= 32) error stop 11
    if (p32_huge /= 31) error stop 12
    if (p32_min  /= 1)  error stop 13

    if (p64_zero /= 0)  error stop 14
    if (p64_neg1 /= 64) error stop 15
    if (p64_huge /= 63) error stop 16
    if (p64_min  /= 1)  error stop 17

    ! Runtime int8 tests
    v8 = 0_int8;  if (popcnt(v8) /= 0) error stop 20
    v8 = 1_int8;  if (popcnt(v8) /= 1) error stop 21
    v8 = -1_int8; if (popcnt(v8) /= 8) error stop 22
    v8 = -2_int8; if (popcnt(v8) /= 7) error stop 23
    v8 = huge(0_int8); if (popcnt(v8) /= 7) error stop 24
    v8 = -huge(0_int8) - 1_int8; if (popcnt(v8) /= 1) error stop 25
    v8 = 85_int8; if (popcnt(v8) /= 4) error stop 26

    ! Runtime int16 tests
    v16 = 0_int16;  if (popcnt(v16) /= 0)  error stop 30
    v16 = 1_int16;  if (popcnt(v16) /= 1)  error stop 31
    v16 = -1_int16; if (popcnt(v16) /= 16) error stop 32
    v16 = -2_int16; if (popcnt(v16) /= 15) error stop 33
    v16 = huge(0_int16); if (popcnt(v16) /= 15) error stop 34
    v16 = -huge(0_int16) - 1_int16; if (popcnt(v16) /= 1) error stop 35
    v16 = 21845_int16; if (popcnt(v16) /= 8) error stop 36

    ! Runtime int32 tests
    v32 = 0_int32;  if (popcnt(v32) /= 0)  error stop 40
    v32 = 1_int32;  if (popcnt(v32) /= 1)  error stop 41
    v32 = -1_int32; if (popcnt(v32) /= 32) error stop 42
    v32 = -501_int32; if (popcnt(v32) /= 26) error stop 43
    v32 = huge(0_int32); if (popcnt(v32) /= 31) error stop 44
    v32 = -huge(0_int32) - 1_int32; if (popcnt(v32) /= 1) error stop 45
    do i = 0, 30
        v32 = ishft(1_int32, i)
        if (popcnt(v32) /= 1) error stop 46
    end do

    ! Runtime int64 tests
    v64 = 0_int64;  if (popcnt(v64) /= 0)  error stop 50
    v64 = 1_int64;  if (popcnt(v64) /= 1)  error stop 51
    v64 = -1_int64; if (popcnt(v64) /= 64) error stop 52
    v64 = -3526282829_int64; if (popcnt(v64) /= 48) error stop 53
    v64 = huge(0_int64); if (popcnt(v64) /= 63) error stop 54
    v64 = -huge(0_int64) - 1_int64; if (popcnt(v64) /= 1) error stop 55
    do i = 0, 62
        v64 = ishft(1_int64, i)
        if (popcnt(v64) /= 1) error stop 56
    end do

    ! Nested popcnt and associate
    v32 = -1_int32
    if (popcnt(popcnt(v32)) /= 1) error stop 60
    associate(alias_v => v64)
        v64 = -1_int64
        if (popcnt(alias_v) /= 64) error stop 61
    end associate

    ! Elemental array arguments across all kinds
    a8  = [0_int8, 1_int8, -1_int8, huge(0_int8), -huge(0_int8) - 1_int8]
    r = popcnt(a8)
    if (any(r /= [0, 1, 8, 7, 1])) error stop 70

    a16 = [0_int16, 1_int16, -1_int16, huge(0_int16), -huge(0_int16) - 1_int16]
    r = popcnt(a16)
    if (any(r /= [0, 1, 16, 15, 1])) error stop 71

    a32 = [0_int32, 1_int32, -1_int32, huge(0_int32), -huge(0_int32) - 1_int32]
    r = popcnt(a32)
    if (any(r /= [0, 1, 32, 31, 1])) error stop 72

    a64 = [0_int64, 1_int64, -1_int64, huge(0_int64), -huge(0_int64) - 1_int64]
    r = popcnt(a64)
    if (any(r /= [0, 1, 64, 63, 1])) error stop 73

    ! Loop reduction check (matches #22329 pattern)
    total = 0
    do i = 1, 1000
        total = total + popcnt(i)
    end do
    if (total /= 4938) error stop 80

    print *, "ok"
end program intrinsics_popcnt_01
