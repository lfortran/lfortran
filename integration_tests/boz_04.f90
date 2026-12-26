! A BOZ literal constant as an argument of a bit intrinsic is converted to the
! kind of the other integer argument (#19028, #18299).
program boz_04
    use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64
    implicit none
    integer(int8) :: a
    integer(int16) :: b
    integer(int32) :: c
    integer(int64) :: d, v(2)
    integer(int64), parameter :: high = iand(-1_int64, z'FFFFFFFF00000000')

    a = 85_int8
    b = 32767_int16
    c = -1
    d = 2_int64**40 + 3

    if (iand(d, z'FFFFFFFF00000000') /= 2_int64**40) error stop 1
    if (iand(z'00000000FFFF000F', d) /= 3) error stop 2
    if (ior(d, z'4') /= 2_int64**40 + 7) error stop 3
    if (ieor(d, o'1') /= 2_int64**40 + 2) error stop 4
    if (kind(iand(d, b'1111')) /= int64) error stop 5
    if (high /= -4294967296_int64) error stop 6

    if (iand(a, z'F0') /= 80_int8) error stop 7
    if (kind(iand(a, z'F0')) /= int8) error stop 8
    if (ior(b, z'8000') /= -1_int16) error stop 9
    if (iand(c, z'FFFF0000') /= -65536) error stop 10
    if (ieor(z'FFFFFFFF', c) /= 0) error stop 11

    if (merge_bits(b, o'12345', b) /= 32767_int16) error stop 12
    if (merge_bits(d, d + 1, z'FFFFFFFFFFFFFFFF') /= d) error stop 13
    if (kind(merge_bits(z'1', d, d)) /= int64) error stop 14
    if (dshiftl(d, z'8000000000000000', 1) /= 2 * d + 1) error stop 15
    if (dshiftr(z'1', d, 1) /= ior(ishft(d, -1), ishft(1_int64, 63))) error stop 16

    v = [d, -1_int64]
    v = iand(v, z'FFFFFFFF00000000')
    if (any(v /= [2_int64**40, high])) error stop 17
    print *, high, v
end program
