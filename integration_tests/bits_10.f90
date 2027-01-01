module bits_10_m
    ! IBITS with LEN equal to BIT_SIZE(I) and one less, at run time and in constant
    ! expressions, and ISHFTC of integer(16) with SIZE one less than BIT_SIZE
    implicit none

    integer(1), parameter :: c1 = ibits(-7_1, 0, 8)
    integer(2), parameter :: c2 = ibits(-300_2, 0, bit_size(0_2))
    integer(4), parameter :: c4 = ibits(-123456789, 0, 32)
    integer(8), parameter :: c8 = ibits(-5000000000_8, 0, 64)
    integer(4), parameter :: d4 = ibits(-1, 0, 31)
    integer(4), parameter :: e4 = ibits(-1, 1, 31)
    integer(8), parameter :: d8 = ibits(-1_8, 0, 63)
    integer(8), parameter :: e8 = ibits(-1_8, 20, 40)
    integer(8), parameter :: f8 = ibits(-2_8, 0, 32)
    integer(4), parameter :: a4(3) = ibits([-1, 5, -8], 0, [32, 32, 3])

contains

    elemental integer function reversed_bytes(i) result(r)
        integer, intent(in) :: i
        integer :: k
        r = 0
        do k = 0, bit_size(i) - 8, 8
            r = ior(shiftl(r, 8), ibits(i, k, 8))
        end do
        r = ibits(r, 0, bit_size(r))
    end function

end module

program bits_10
    use bits_10_m
    implicit none
    integer(1) :: i1
    integer(2) :: i2
    integer(4) :: i4, v(4), n(4)
    integer(8) :: i8
    integer(16) :: i16
    integer :: zero, full

    if (c1 /= -7_1) error stop 1
    if (c2 /= -300_2) error stop 2
    if (c4 /= -123456789) error stop 3
    if (c8 /= -5000000000_8) error stop 4
    if (d4 /= huge(d4)) error stop 5
    if (e4 /= huge(e4)) error stop 6
    if (d8 /= huge(d8)) error stop 7
    if (e8 /= 1099511627775_8) error stop 8
    if (f8 /= 4294967294_8) error stop 9
    if (any(a4 /= [-1, 5, 0])) error stop 10

    zero = command_argument_count()   ! 0, not known to the compiler
    full = zero + 8
    i1 = -7_1
    if (ibits(i1, zero, full) /= -7_1) error stop 11
    if (ibits(i1, zero, full - 1) /= 121_1) error stop 12
    full = zero + 16
    i2 = -300_2
    if (ibits(i2, zero, full) /= -300_2) error stop 13
    if (ibits(i2, zero, full - 1) /= 32468_2) error stop 14
    full = zero + 32
    i4 = -123456789
    if (ibits(i4, zero, full) /= -123456789) error stop 15
    if (ibits(i4, zero, full - 1) /= 2024026859) error stop 16
    if (ibits(i4, zero + 1, full - 1) /= 2085755253) error stop 17
    if (ibits(i4, zero + 31, full - 31) /= 1) error stop 18
    if (ibits(i4, zero + 32, full - 32) /= 0) error stop 19
    if (ibits(i4, zero, zero) /= 0) error stop 20
    full = zero + 64
    i8 = -5000000000_8
    if (ibits(i8, zero, full) /= -5000000000_8) error stop 21
    if (ibits(i8, zero, full - 1) /= 9223372031854775808_16) error stop 22
    if (ibits(i8, zero + 32, full - 32) /= 4294967294_8) error stop 23
    full = zero + 128
    i16 = -9_16
    if (ibits(i16, zero, full) /= -9_16) error stop 24
    if (ibits(i16, zero, full - 1) /= huge(i16) - 8_16) error stop 25
    if (ishftc(1_16 + zero, -1, full - 1) /= 2_16**126) error stop 26
    if (ishftc(2_16**126 + zero, 1, full - 1) /= 1_16) error stop 27

    v = [-1, 0, 77, -2147483647]
    n = [32, 32, 6, 31] + zero
    v = ibits(v, zero, n)
    if (any(v /= [-1, 0, 13, 1])) error stop 28

    if (reversed_bytes(16909060 + zero) /= 67305985) error stop 29
    if (reversed_bytes(-2 + zero) /= -16777217) error stop 30
    print *, "ok"
end program
