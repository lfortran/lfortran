program cshift_large_shift_01
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none

    integer :: a1(3), r1(3), s
    integer(int8) :: s1
    integer(int16) :: s2
    integer(int64) :: s8
    integer :: a2(2, 3), r2(2, 3), sh2_d1(3), sh2_d2(2), d
    integer(int64) :: sh2_d1_8(3)
    integer :: a3(2, 3, 2), r3(2, 3, 2), sh3_d2(2, 2)
    integer, allocatable :: z1(:), zr1(:), z2(:, :), zr2(:, :), sh_z(:), xlb(:)
    integer :: k

    ! 1D runtime scalar shifts: large positive, large negative, multiples of n
    a1 = [1, 2, 3]
    s = 50
    r1 = cshift(a1, s)
    if (any(r1 /= [3, 1, 2])) error stop 1

    s = -50
    r1 = cshift(a1, s)
    if (any(r1 /= [2, 3, 1])) error stop 2

    s = 3
    r1 = cshift(a1, s)
    if (any(r1 /= [1, 2, 3])) error stop 3

    s = -3
    r1 = cshift(a1, s)
    if (any(r1 /= [1, 2, 3])) error stop 4

    s = 0
    r1 = cshift(a1, s)
    if (any(r1 /= [1, 2, 3])) error stop 5

    s = 6
    r1 = cshift(a1, s)
    if (any(r1 /= [1, 2, 3])) error stop 6

    s = -6
    r1 = cshift(a1, s)
    if (any(r1 /= [1, 2, 3])) error stop 7

    ! Extreme int32 shifts (including INT32_MIN)
    s = huge(0_int32) ! 2147483647 mod 3 = 1
    r1 = cshift(a1, s)
    if (any(r1 /= [2, 3, 1])) error stop 8

    s = -huge(0_int32) - 1_int32 ! -2147483648 modulo 3 = 1
    r1 = cshift(a1, s)
    if (any(r1 /= [2, 3, 1])) error stop 9

    ! Narrow and wide integer kinds for shift
    s1 = 50_int8
    r1 = cshift(a1, s1)
    if (any(r1 /= [3, 1, 2])) error stop 10

    s1 = -50_int8
    r1 = cshift(a1, s1)
    if (any(r1 /= [2, 3, 1])) error stop 11

    s2 = 500_int16 ! 500 mod 3 = 2
    r1 = cshift(a1, s2)
    if (any(r1 /= [3, 1, 2])) error stop 12

    s8 = 5000000000_int64 ! 5000000000 mod 3 = 2 (exceeds int32 range)
    r1 = cshift(a1, s8)
    if (any(r1 /= [3, 1, 2])) error stop 13

    s8 = -5000000000_int64 ! -5000000000 modulo 3 = 1
    r1 = cshift(a1, s8)
    if (any(r1 /= [2, 3, 1])) error stop 14

    ! 2D scalar shift along dim=1, dim=2, and runtime dim
    a2 = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    s = 7 ! 7 mod 2 = 1
    r2 = cshift(a2, s, dim=1)
    if (any(r2 /= reshape([2, 1, 4, 3, 6, 5], [2, 3]))) error stop 15

    s = -7 ! -7 modulo 2 = 1
    r2 = cshift(a2, s, dim=1)
    if (any(r2 /= reshape([2, 1, 4, 3, 6, 5], [2, 3]))) error stop 16

    s = 50 ! 50 mod 3 = 2
    r2 = cshift(a2, s, dim=2)
    if (any(r2 /= reshape([5, 6, 1, 2, 3, 4], [2, 3]))) error stop 17

    s = -50 ! -50 modulo 3 = 1
    d = 2
    r2 = cshift(a2, s, dim=d)
    if (any(r2 /= reshape([3, 4, 5, 6, 1, 2], [2, 3]))) error stop 18

    ! 2D array-valued shift along dim=1, dim=2, and runtime dim
    sh2_d1 = [5, -4, -3] ! mod 2 -> [1, 0, 1]
    r2 = cshift(a2, sh2_d1, dim=1)
    if (any(r2 /= reshape([2, 1, 3, 4, 6, 5], [2, 3]))) error stop 19

    sh2_d1_8 = [5000000001_int64, -5000000000_int64, -3_int64] ! mod 2 -> [1, 0, 1]
    r2 = cshift(a2, sh2_d1_8, dim=1)
    if (any(r2 /= reshape([2, 1, 3, 4, 6, 5], [2, 3]))) error stop 20

    sh2_d2 = [50, -50] ! modulo 3 -> [2, 1]
    r2 = cshift(a2, sh2_d2, dim=2)
    if (any(r2 /= reshape([5, 4, 1, 6, 3, 2], [2, 3]))) error stop 21

    d = 2
    r2 = cshift(a2, sh2_d2, dim=d)
    if (any(r2 /= reshape([5, 4, 1, 6, 3, 2], [2, 3]))) error stop 22

    ! 3D scalar and array-valued shifts
    a3 = reshape([(k, k = 1, 12)], [2, 3, 2])
    s = 50 ! 50 mod 3 = 2
    r3 = cshift(a3, s, dim=2)
    if (any(r3 /= cshift(a3, 2, dim=2))) error stop 23

    sh3_d2 = reshape([50, -50, 6, -9], [2, 2]) ! modulo 3 -> [2, 1, 0, 0]
    r3 = cshift(a3, sh3_d2, dim=2)
    if (any(r3 /= cshift(a3, reshape([2, 1, 0, 0], [2, 2]), dim=2))) error stop 24

    ! Zero-sized arrays (must not divide by zero)
    allocate(z1(0), zr1(0))
    s = 50
    zr1 = cshift(z1, s)
    if (size(zr1) /= 0) error stop 25

    s = -50
    zr1 = cshift(z1, s)
    if (size(zr1) /= 0) error stop 26

    allocate(z2(0, 3), zr2(0, 3), sh_z(3))
    sh_z = [50, -50, 0]
    zr2 = cshift(z2, s, dim=1)
    if (size(zr2) /= 0) error stop 27

    zr2 = cshift(z2, sh_z, dim=1)
    if (size(zr2) /= 0) error stop 28

    deallocate(z2, zr2, sh_z)
    allocate(z2(3, 0), zr2(3, 0), sh_z(0))
    zr2 = cshift(z2, s, dim=1)
    if (size(zr2) /= 0) error stop 29

    zr2 = cshift(z2, sh_z, dim=1)
    if (size(zr2) /= 0) error stop 30

    ! Allocatable array with non-1 lower bound
    allocate(xlb(0:2))
    xlb = [10, 20, 30]
    s = 50
    r1 = cshift(xlb, s)
    if (any(r1 /= [30, 10, 20])) error stop 31

    s = -50
    r1 = cshift(xlb, s)
    if (any(r1 /= [20, 30, 10])) error stop 32

    print *, "ok"
end program
