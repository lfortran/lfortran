program shift_compiletime_wraparound_01
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none

    integer(int8), parameter :: min8 = -huge(0_int8) - 1_int8
    integer(int16), parameter :: min16 = -huge(0_int16) - 1_int16
    integer(int32), parameter :: min32 = -huge(0_int32) - 1_int32
    integer(int64), parameter :: min64 = -huge(0_int64) - 1_int64

    ! Compile-time scalar parameters: shiftl
    integer(int8), parameter :: sl8_sign = shiftl(1_int8, 7)
    integer(int8), parameter :: sl8_wrap = shiftl(85_int8, 3)
    integer(int8), parameter :: sl8_neg = shiftl(-1_int8, 3)
    integer(int8), parameter :: sl8_full = shiftl(-1_int8, 8)

    integer(int16), parameter :: sl16_sign = shiftl(1_int16, 15)
    integer(int16), parameter :: sl16_wrap = shiftl(21845_int16, 5)
    integer(int16), parameter :: sl16_neg = shiftl(-1_int16, 5)
    integer(int16), parameter :: sl16_full = shiftl(-1_int16, 16)

    integer(int32), parameter :: sl32_sign = shiftl(1_int32, 31)
    integer(int32), parameter :: sl32_wrap = shiftl(1431655765_int32, 9)
    integer(int32), parameter :: sl32_neg = shiftl(-1431655766_int32, 9)
    integer(int32), parameter :: sl32_full = shiftl(-1_int32, 32)

    integer(int64), parameter :: sl64_sign = shiftl(1_int64, 63)
    integer(int64), parameter :: sl64_wrap = shiftl(6148914691236517205_int64, 9)
    integer(int64), parameter :: sl64_full = shiftl(-1_int64, 64)

    ! Compile-time array parameters: shiftl
    integer(int8), parameter :: sl8_arr(3) = shiftl([85_int8, -86_int8, -1_int8], 3)
    integer(int16), parameter :: sl16_arr(3) = shiftl([21845_int16, -21846_int16, -1_int16], 5)
    integer(int32), parameter :: sl32_arr(3) = shiftl([1431655765_int32, -1431655766_int32, -1_int32], 9)
    integer(int64), parameter :: sl64_arr(3) = shiftl([6148914691236517205_int64, -6148914691236517206_int64, -1_int64], 9)

    ! Compile-time array parameters: shiftr (including shift=0 on negative values)
    integer(int8), parameter :: sr8_zero(2) = shiftr([-1_int8, min8], 0)
    integer(int16), parameter :: sr16_zero(2) = shiftr([-1_int16, min16], 0)
    integer(int32), parameter :: sr32_zero(2) = shiftr([-1_int32, min32], 0)
    integer(int64), parameter :: sr64_zero(2) = shiftr([-1_int64, min64], 0)

    integer(int8), parameter :: sr8_arr(2) = shiftr([-1_int8, min8], 1)
    integer(int16), parameter :: sr16_arr(2) = shiftr([-1_int16, min16], 1)
    integer(int32), parameter :: sr32_arr(2) = shiftr([-1_int32, min32], 1)
    integer(int64), parameter :: sr64_arr(2) = shiftr([-1_int64, min64], 1)

    ! Compile-time array parameters: ishft (positive, zero, negative)
    integer(int8), parameter :: is8_pos(3) = ishft([85_int8, -86_int8, -1_int8], 3)
    integer(int16), parameter :: is16_pos(3) = ishft([21845_int16, -21846_int16, -1_int16], 5)
    integer(int32), parameter :: is32_pos(3) = ishft([1431655765_int32, -1431655766_int32, -1_int32], 9)
    integer(int64), parameter :: is64_pos(3) = ishft([6148914691236517205_int64, -6148914691236517206_int64, -1_int64], 9)

    integer(int8), parameter :: is8_zero(2) = ishft([-1_int8, min8], 0)
    integer(int16), parameter :: is16_zero(2) = ishft([-1_int16, min16], 0)
    integer(int32), parameter :: is32_zero(2) = ishft([-1_int32, min32], 0)
    integer(int64), parameter :: is64_zero(2) = ishft([-1_int64, min64], 0)

    integer(int8), parameter :: is8_neg(2) = ishft([-1_int8, min8], -1)
    integer(int16), parameter :: is16_neg(2) = ishft([-1_int16, min16], -1)
    integer(int32), parameter :: is32_neg(2) = ishft([-1_int32, min32], -1)
    integer(int64), parameter :: is64_neg(2) = ishft([-1_int64, min64], -1)

    ! Compile-time array parameters: dshiftl
    integer(int8), parameter :: dsl8_0(2) = dshiftl([-1_int8, 85_int8], [-86_int8, -1_int8], 0)
    integer(int8), parameter :: dsl8_mid(2) = dshiftl([85_int8, -86_int8], [-1_int8, 15_int8], 3)
    integer(int8), parameter :: dsl8_full(2) = dshiftl([85_int8, -86_int8], [-1_int8, min8], 8)

    integer(int16), parameter :: dsl16_0(2) = dshiftl([-1_int16, 21845_int16], [-21846_int16, -1_int16], 0)
    integer(int16), parameter :: dsl16_mid(2) = dshiftl([21845_int16, -21846_int16], [-1_int16, 15_int16], 5)
    integer(int16), parameter :: dsl16_full(2) = dshiftl([21845_int16, -21846_int16], [-1_int16, min16], 16)

    integer(int32), parameter :: dsl32_0(2) = dshiftl([-1_int32, 1431655765_int32], [-1431655766_int32, -1_int32], 0)
    integer(int32), parameter :: dsl32_mid(2) = dshiftl([1431655765_int32, -1431655766_int32], [-1_int32, 15_int32], 9)
    integer(int32), parameter :: dsl32_full(2) = dshiftl([1431655765_int32, -1431655766_int32], [-1_int32, min32], 32)

    integer(int64), parameter :: dsl64_0(2) = dshiftl([-1_int64, 6148914691236517205_int64], [-1_int64, min64], 0)
    integer(int64), parameter :: dsl64_mid(2) = dshiftl([6148914691236517205_int64, -1_int64], [-1_int64, 15_int64], 9)
    integer(int64), parameter :: dsl64_full(2) = dshiftl([1_int64, 2_int64], [-1_int64, min64], 64)

    ! Compile-time array parameters: dshiftr
    integer(int8), parameter :: dsr8_0(2) = dshiftr([-86_int8, -1_int8], [-1_int8, min8], 0)
    integer(int8), parameter :: dsr8_mid(2) = dshiftr([-1_int8, 1_int8], [85_int8, -86_int8], 3)
    integer(int8), parameter :: dsr8_full(2) = dshiftr([-1_int8, min8], [85_int8, -86_int8], 8)

    integer(int16), parameter :: dsr16_0(2) = dshiftr([-21846_int16, -1_int16], [-1_int16, min16], 0)
    integer(int16), parameter :: dsr16_mid(2) = dshiftr([-1_int16, 1_int16], [21845_int16, -21846_int16], 5)
    integer(int16), parameter :: dsr16_full(2) = dshiftr([-1_int16, min16], [21845_int16, -21846_int16], 16)

    integer(int32), parameter :: dsr32_0(2) = dshiftr([-1431655766_int32, -1_int32], [-1_int32, min32], 0)
    integer(int32), parameter :: dsr32_mid(2) = dshiftr([-1_int32, 1_int32], [1431655765_int32, -1431655766_int32], 9)
    integer(int32), parameter :: dsr32_full(2) = dshiftr([-1_int32, min32], [1431655765_int32, -1431655766_int32], 32)

    integer(int64), parameter :: dsr64_0(2) = dshiftr([1_int64, 2_int64], [-1_int64, min64], 0)
    integer(int64), parameter :: dsr64_mid(2) = dshiftr([-1_int64, 1_int64], [6148914691236517205_int64, -1_int64], 9)
    integer(int64), parameter :: dsr64_full(2) = dshiftr([-1_int64, min64], [1_int64, 2_int64], 64)

    ! Compile-time array parameters: ishftc (including |shift| == size == bit_size)
    integer(int8), parameter :: ic8_arr(2) = ishftc([85_int8, -1_int8], 3, 8)
    integer(int8), parameter :: ic8_full(2) = ishftc([85_int8, -1_int8], 8, 8)
    integer(int16), parameter :: ic16_arr(2) = ishftc([21845_int16, -1_int16], 5, 16)
    integer(int32), parameter :: ic32_arr(2) = ishftc([1431655765_int32, -1_int32], 9, 32)
    integer(int64), parameter :: ic64_arr(2) = ishftc([6148914691236517205_int64, -1_int64], 9, 64)
    integer(int64), parameter :: ic64_full_p(2) = ishftc([6148914691236517205_int64, -1_int64], 64, 64)
    integer(int64), parameter :: ic64_full_n(2) = ishftc([6148914691236517205_int64, -1_int64], -64, 64)

    ! Runtime variables to cross-check compile-time against runtime
    integer(int8) :: r8(3), r8_b(2)
    integer(int16) :: r16(3), r16_b(2)
    integer(int32) :: r32(3), r32_b(2)
    integer(int64) :: r64(3), r64_b(2)
    integer :: s

    ! Verify shiftl compile-time scalars
    if (sl8_sign /= min8) error stop 1
    if (sl8_wrap /= -88_int8) error stop 2
    if (sl8_neg /= -8_int8) error stop 3
    if (sl8_full /= 0_int8) error stop 4

    if (sl16_sign /= min16) error stop 5
    if (sl16_wrap /= -21856_int16) error stop 6
    if (sl16_neg /= -32_int16) error stop 7
    if (sl16_full /= 0_int16) error stop 8

    if (sl32_sign /= min32) error stop 9
    if (sl32_wrap /= -1431655936_int32) error stop 10
    if (sl32_neg /= 1431655424_int32) error stop 11
    if (sl32_full /= 0_int32) error stop 12

    if (sl64_sign /= min64) error stop 13
    if (sl64_wrap /= -6148914691236517376_int64) error stop 14
    if (sl64_full /= 0_int64) error stop 15

    ! Verify shiftl compile-time arrays against runtime
    r8 = [85_int8, -86_int8, -1_int8]
    s = 3
    if (any(sl8_arr /= [-88_int8, 80_int8, -8_int8])) error stop 16
    if (any(sl8_arr /= shiftl(r8, s))) error stop 17

    r16 = [21845_int16, -21846_int16, -1_int16]
    s = 5
    if (any(sl16_arr /= [-21856_int16, 21824_int16, -32_int16])) error stop 18
    if (any(sl16_arr /= shiftl(r16, s))) error stop 19

    r32 = [1431655765_int32, -1431655766_int32, -1_int32]
    s = 9
    if (any(sl32_arr /= [-1431655936_int32, 1431655424_int32, -512_int32])) error stop 20
    if (any(sl32_arr /= shiftl(r32, s))) error stop 21

    r64 = [6148914691236517205_int64, -6148914691236517206_int64, -1_int64]
    s = 9
    if (any(sl64_arr /= [-6148914691236517376_int64, 6148914691236516864_int64, -512_int64])) error stop 22
    if (any(sl64_arr /= shiftl(r64, s))) error stop 23

    ! Verify shiftr compile-time arrays (shift=0 and shift=1) against runtime
    s = 0
    r8_b = [-1_int8, min8]
    if (any(sr8_zero /= r8_b)) error stop 24
    if (any(sr8_zero /= shiftr(r8_b, s))) error stop 25

    r16_b = [-1_int16, min16]
    if (any(sr16_zero /= r16_b)) error stop 26
    if (any(sr16_zero /= shiftr(r16_b, s))) error stop 27

    r32_b = [-1_int32, min32]
    if (any(sr32_zero /= r32_b)) error stop 28
    if (any(sr32_zero /= shiftr(r32_b, s))) error stop 29

    r64_b = [-1_int64, min64]
    if (any(sr64_zero /= r64_b)) error stop 30
    if (any(sr64_zero /= shiftr(r64_b, s))) error stop 31

    s = 1
    if (any(sr8_arr /= shiftr(r8_b, s))) error stop 32
    if (any(sr16_arr /= shiftr(r16_b, s))) error stop 33
    if (any(sr32_arr /= shiftr(r32_b, s))) error stop 34
    if (any(sr64_arr /= shiftr(r64_b, s))) error stop 35

    ! Verify ishft compile-time arrays against runtime
    s = 3
    if (any(is8_pos /= ishft(r8, s))) error stop 36
    s = 5
    if (any(is16_pos /= ishft(r16, s))) error stop 37
    s = 9
    if (any(is32_pos /= ishft(r32, s))) error stop 38
    if (any(is64_pos /= ishft(r64, s))) error stop 39

    s = 0
    if (any(is8_zero /= r8_b) .or. any(is8_zero /= ishft(r8_b, s))) error stop 40
    if (any(is16_zero /= r16_b) .or. any(is16_zero /= ishft(r16_b, s))) error stop 41
    if (any(is32_zero /= r32_b) .or. any(is32_zero /= ishft(r32_b, s))) error stop 42
    if (any(is64_zero /= r64_b) .or. any(is64_zero /= ishft(r64_b, s))) error stop 43

    s = -1
    if (any(is8_neg /= ishft(r8_b, s))) error stop 44
    if (any(is16_neg /= ishft(r16_b, s))) error stop 45
    if (any(is32_neg /= ishft(r32_b, s))) error stop 46
    if (any(is64_neg /= ishft(r64_b, s))) error stop 47

    ! Verify dshiftl compile-time arrays against runtime
    s = 0
    if (any(dsl8_0 /= dshiftl([-1_int8, 85_int8], [-86_int8, -1_int8], s))) error stop 48
    if (any(dsl16_0 /= dshiftl([-1_int16, 21845_int16], [-21846_int16, -1_int16], s))) error stop 49
    if (any(dsl32_0 /= dshiftl([-1_int32, 1431655765_int32], [-1431655766_int32, -1_int32], s))) error stop 50
    if (any(dsl64_0 /= dshiftl([-1_int64, 6148914691236517205_int64], [-1_int64, min64], s))) error stop 51

    s = 3
    if (any(dsl8_mid /= dshiftl([85_int8, -86_int8], [-1_int8, 15_int8], s))) error stop 52
    s = 5
    if (any(dsl16_mid /= dshiftl([21845_int16, -21846_int16], [-1_int16, 15_int16], s))) error stop 53
    s = 9
    if (any(dsl32_mid /= dshiftl([1431655765_int32, -1431655766_int32], [-1_int32, 15_int32], s))) error stop 54
    if (any(dsl64_mid /= dshiftl([6148914691236517205_int64, -1_int64], [-1_int64, 15_int64], s))) error stop 55

    s = 8
    if (any(dsl8_full /= [-1_int8, min8]) .or. any(dsl8_full /= dshiftl([85_int8, -86_int8], [-1_int8, min8], s))) error stop 56
    s = 16
    if (any(dsl16_full /= [-1_int16, min16]) .or. any(dsl16_full /= dshiftl([21845_int16, -21846_int16], [-1_int16, min16], s))) error stop 57
    s = 32
    if (any(dsl32_full /= [-1_int32, min32]) .or. any(dsl32_full /= dshiftl([1431655765_int32, -1431655766_int32], [-1_int32, min32], s))) error stop 58
    s = 64
    if (any(dsl64_full /= [-1_int64, min64]) .or. any(dsl64_full /= dshiftl([1_int64, 2_int64], [-1_int64, min64], s))) error stop 59

    ! Verify dshiftr compile-time arrays against runtime
    s = 0
    if (any(dsr8_0 /= r8_b) .or. any(dsr8_0 /= dshiftr([-86_int8, -1_int8], r8_b, s))) error stop 60
    if (any(dsr16_0 /= r16_b) .or. any(dsr16_0 /= dshiftr([-21846_int16, -1_int16], r16_b, s))) error stop 61
    if (any(dsr32_0 /= r32_b) .or. any(dsr32_0 /= dshiftr([-1431655766_int32, -1_int32], r32_b, s))) error stop 62
    if (any(dsr64_0 /= r64_b) .or. any(dsr64_0 /= dshiftr([1_int64, 2_int64], r64_b, s))) error stop 63

    s = 3
    if (any(dsr8_mid /= dshiftr([-1_int8, 1_int8], [85_int8, -86_int8], s))) error stop 64
    s = 5
    if (any(dsr16_mid /= dshiftr([-1_int16, 1_int16], [21845_int16, -21846_int16], s))) error stop 65
    s = 9
    if (any(dsr32_mid /= dshiftr([-1_int32, 1_int32], [1431655765_int32, -1431655766_int32], s))) error stop 66
    if (any(dsr64_mid /= dshiftr([-1_int64, 1_int64], [6148914691236517205_int64, -1_int64], s))) error stop 67

    s = 8
    if (any(dsr8_full /= r8_b) .or. any(dsr8_full /= dshiftr(r8_b, [85_int8, -86_int8], s))) error stop 68
    s = 16
    if (any(dsr16_full /= r16_b) .or. any(dsr16_full /= dshiftr(r16_b, [21845_int16, -21846_int16], s))) error stop 69
    s = 32
    if (any(dsr32_full /= r32_b) .or. any(dsr32_full /= dshiftr(r32_b, [1431655765_int32, -1431655766_int32], s))) error stop 70
    s = 64
    if (any(dsr64_full /= r64_b) .or. any(dsr64_full /= dshiftr(r64_b, [1_int64, 2_int64], s))) error stop 71

    ! Verify ishftc compile-time arrays
    if (any(ic8_arr /= [-86_int8, -1_int8])) error stop 72
    if (any(ic8_full /= [85_int8, -1_int8])) error stop 73
    if (any(ic16_arr /= [-21846_int16, -1_int16])) error stop 74
    if (any(ic32_arr /= [-1431655766_int32, -1_int32])) error stop 75
    if (any(ic64_arr /= [-6148914691236517206_int64, -1_int64])) error stop 76
    if (any(ic64_full_p /= [6148914691236517205_int64, -1_int64])) error stop 77
    if (any(ic64_full_n /= [6148914691236517205_int64, -1_int64])) error stop 78

    print *, "ok"
end program
