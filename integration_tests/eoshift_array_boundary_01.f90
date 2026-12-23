program eoshift_array_boundary_01
    implicit none

    call test_nemo_case()
    call test_rank2_scalar_and_array_shift()
    call test_rank3_all_dims()
    call test_non_unit_lbounds()
    call test_allocatable_and_local_bounds(4, 3)
    call test_zero_sized()
    call test_large_shifts()
    call test_types()
    call test_runtime_dim()
    call test_constant_fold()

    print *, "ok"

contains

    subroutine test_nemo_case()
        real(8) :: zfieldn(4, 3), zmat8(4, 3), zmat2(4, 3), zalias(4, 3)
        integer :: i, j
        do j = 1, 3
            do i = 1, 4
                zfieldn(i, j) = dble(i + 10 * j)
            end do
        end do

        zmat8 = eoshift(zfieldn, SHIFT=-1, BOUNDARY=(/zfieldn(:, 1)/), DIM=2)
        if (any(zmat8(:, 1) /= zfieldn(:, 1))) error stop 1
        if (any(zmat8(:, 2) /= zfieldn(:, 1))) error stop 2
        if (any(zmat8(:, 3) /= zfieldn(:, 2))) error stop 3

        zmat2 = eoshift(zfieldn, SHIFT=-1, BOUNDARY=(/zfieldn(1, :)/), DIM=1)
        if (any(zmat2(1, :) /= zfieldn(1, :))) error stop 4
        if (any(zmat2(2, :) /= zfieldn(1, :))) error stop 5
        if (any(zmat2(3, :) /= zfieldn(2, :))) error stop 6
        if (any(zmat2(4, :) /= zfieldn(3, :))) error stop 7

        ! Aliasing LHS with ARRAY and BOUNDARY section
        zalias = zfieldn
        zalias = eoshift(zalias, SHIFT=-1, BOUNDARY=zalias(:, 1), DIM=2)
        if (any(zalias /= zmat8)) error stop 8

        ! Array expression as BOUNDARY
        zmat8 = eoshift(zfieldn, SHIFT=1, BOUNDARY=2.0d0 * zfieldn(:, 3), DIM=2)
        if (any(zmat8(:, 1) /= zfieldn(:, 2))) error stop 9
        if (any(zmat8(:, 2) /= zfieldn(:, 3))) error stop 10
        if (any(zmat8(:, 3) /= 2.0d0 * zfieldn(:, 3))) error stop 11
    end subroutine

    subroutine test_rank2_scalar_and_array_shift()
        integer :: a(3, 2), res(3, 2)
        integer :: b1(2), b2(3), s1(2), s2(3)
        a = reshape([1, 2, 3, 4, 5, 6], [3, 2])
        b1 = [100, 200]
        b2 = [10, 20, 30]

        res = eoshift(a, 1, boundary=b1, dim=1)
        if (any(res /= reshape([2, 3, 100, 5, 6, 200], [3, 2]))) error stop 20

        res = eoshift(a, -2, boundary=b1, dim=1)
        if (any(res /= reshape([100, 100, 1, 200, 200, 4], [3, 2]))) error stop 21

        res = eoshift(a, 0, boundary=b1, dim=1)
        if (any(res /= a)) error stop 22

        res = eoshift(a, 1, boundary=b2, dim=2)
        if (any(res /= reshape([4, 5, 6, 10, 20, 30], [3, 2]))) error stop 23

        res = eoshift(a, -1, boundary=b2, dim=2)
        if (any(res /= reshape([10, 20, 30, 1, 2, 3], [3, 2]))) error stop 24

        s1 = [2, -1]
        res = eoshift(a, s1, boundary=b1, dim=1)
        if (any(res /= reshape([3, 100, 100, 200, 4, 5], [3, 2]))) error stop 25

        s2 = [1, 0, -1]
        res = eoshift(a, s2, boundary=b2, dim=2)
        if (any(res /= reshape([4, 2, 30, 10, 5, 3], [3, 2]))) error stop 26
    end subroutine

    subroutine test_rank3_all_dims()
        integer :: a(2, 3, 2), res(2, 3, 2)
        integer :: b_d1(3, 2), b_d2(2, 2), b_d3(2, 3)
        integer :: s_d1(3, 2), s_d2(2, 2), s_d3(2, 3)
        integer :: i, j, k

        a = reshape([(i, i = 1, 12)], [2, 3, 2])
        b_d1 = reshape([101, 102, 103, 104, 105, 106], [3, 2])
        b_d2 = reshape([201, 202, 203, 204], [2, 2])
        b_d3 = reshape([301, 302, 303, 304, 305, 306], [2, 3])

        res = eoshift(a, 1, boundary=b_d1, dim=1)
        do k = 1, 2
            do j = 1, 3
                if (res(1, j, k) /= a(2, j, k)) error stop 30
                if (res(2, j, k) /= b_d1(j, k)) error stop 31
            end do
        end do

        res = eoshift(a, -1, boundary=b_d2, dim=2)
        do k = 1, 2
            do i = 1, 2
                if (res(i, 1, k) /= b_d2(i, k)) error stop 32
                if (res(i, 2, k) /= a(i, 1, k)) error stop 33
                if (res(i, 3, k) /= a(i, 2, k)) error stop 34
            end do
        end do

        res = eoshift(a, 1, boundary=b_d3, dim=3)
        do j = 1, 3
            do i = 1, 2
                if (res(i, j, 1) /= a(i, j, 2)) error stop 35
                if (res(i, j, 2) /= b_d3(i, j)) error stop 36
            end do
        end do

        s_d1 = reshape([1, -1, 0, 2, -2, 1], [3, 2])
        res = eoshift(a, s_d1, boundary=b_d1, dim=1)
        if (res(1, 1, 1) /= a(2, 1, 1) .or. res(2, 1, 1) /= b_d1(1, 1)) error stop 37
        if (res(1, 2, 1) /= b_d1(2, 1) .or. res(2, 2, 1) /= a(1, 2, 1)) error stop 38
        if (res(1, 3, 1) /= a(1, 3, 1) .or. res(2, 3, 1) /= a(2, 3, 1)) error stop 39
        if (res(1, 1, 2) /= b_d1(1, 2) .or. res(2, 1, 2) /= b_d1(1, 2)) error stop 40
        if (res(1, 2, 2) /= b_d1(2, 2) .or. res(2, 2, 2) /= b_d1(2, 2)) error stop 41
        if (res(1, 3, 2) /= a(2, 3, 2) .or. res(2, 3, 2) /= b_d1(3, 2)) error stop 42

        s_d2 = reshape([1, -2, 0, 3], [2, 2])
        res = eoshift(a, s_d2, boundary=b_d2, dim=2)
        if (any(res(1, :, 1) /= [a(1, 2, 1), a(1, 3, 1), b_d2(1, 1)])) error stop 43
        if (any(res(2, :, 1) /= [b_d2(2, 1), b_d2(2, 1), a(2, 1, 1)])) error stop 44
        if (any(res(1, :, 2) /= a(1, :, 2))) error stop 45
        if (any(res(2, :, 2) /= [b_d2(2, 2), b_d2(2, 2), b_d2(2, 2)])) error stop 46

        s_d3 = reshape([1, -1, 0, 1, -1, 2], [2, 3])
        res = eoshift(a, s_d3, boundary=b_d3, dim=3)
        if (res(1, 1, 1) /= a(1, 1, 2) .or. res(1, 1, 2) /= b_d3(1, 1)) error stop 47
        if (res(2, 1, 1) /= b_d3(2, 1) .or. res(2, 1, 2) /= a(2, 1, 1)) error stop 48
        if (res(2, 3, 1) /= b_d3(2, 3) .or. res(2, 3, 2) /= b_d3(2, 3)) error stop 49
    end subroutine

    subroutine test_non_unit_lbounds()
        integer :: a(0:2, -1:0), res(3, 2)
        integer :: b1(-5:-4), b2(10:12), s1(7:8)
        a = reshape([1, 2, 3, 4, 5, 6], [3, 2])
        b1 = [91, 92]
        b2 = [81, 82, 83]
        s1 = [1, -1]

        res = eoshift(a, 1, boundary=b1, dim=1)
        if (any(res /= reshape([2, 3, 91, 5, 6, 92], [3, 2]))) error stop 50

        res = eoshift(a, -1, boundary=b2, dim=2)
        if (any(res /= reshape([81, 82, 83, 1, 2, 3], [3, 2]))) error stop 51

        res = eoshift(a, s1, boundary=b1, dim=1)
        if (any(res /= reshape([2, 3, 91, 92, 4, 5], [3, 2]))) error stop 52
    end subroutine

    subroutine test_allocatable_and_local_bounds(m, n)
        integer, intent(in) :: m, n
        real(8) :: a(m, n), b_loc(n), res(m, n)
        real(8), allocatable :: a_alloc(:, :), b_alloc(:), r_alloc(:, :)
        integer :: s_loc(n)
        integer :: i, j

        do j = 1, n
            b_loc(j) = -100.0d0 * j
            s_loc(j) = j - 2
            do i = 1, m
                a(i, j) = dble(i + 10 * j)
            end do
        end do

        res = eoshift(a, 1, boundary=b_loc, dim=1)
        if (any(res(1:m-1, :) /= a(2:m, :))) error stop 60
        if (any(res(m, :) /= b_loc)) error stop 61

        res = eoshift(a, s_loc, boundary=b_loc, dim=1)
        if (res(1, 1) /= b_loc(1) .or. any(res(2:m, 1) /= a(1:m-1, 1))) error stop 62
        if (any(res(:, 2) /= a(:, 2))) error stop 63
        if (any(res(1:m-1, 3) /= a(2:m, 3)) .or. res(m, 3) /= b_loc(3)) error stop 64

        allocate(a_alloc(0:m-1, 0:n-1), b_alloc(-1:m-2), r_alloc(m, n))
        a_alloc = a
        do i = 1, m
            b_alloc(i - 2) = -1.0d0 * i
        end do
        r_alloc = eoshift(a_alloc, -1, boundary=b_alloc, dim=2)
        if (any(r_alloc(:, 1) /= b_alloc)) error stop 65
        if (any(r_alloc(:, 2:n) /= a(:, 1:n-1))) error stop 66
    end subroutine

    subroutine test_zero_sized()
        real, dimension(1, 0) :: a, c
        real, dimension(0, 2) :: a2
        real :: b2(2)
        a = 0.0; c = 0.0
        a = eoshift(a, 1, boundary=c(1, :))
        if (size(a) /= 0) error stop 70

        b2 = [5.0, 6.0]
        a2 = eoshift(a2, 1, boundary=b2, dim=1)
        if (size(a2) /= 0) error stop 71
        a2 = eoshift(a2, -1, boundary=b2, dim=1)
        if (size(a2) /= 0) error stop 72
    end subroutine

    subroutine test_large_shifts()
        integer :: a(2, 3), res(2, 3), b1(3), b2(2), s1(3)
        integer :: v(3), vr(3)
        integer(8) :: s8
        a = reshape([1, 2, 3, 4, 5, 6], [2, 3])
        b1 = [70, 80, 90]
        b2 = [11, 22]

        res = eoshift(a, 5, boundary=b1, dim=1)
        if (any(res /= reshape([70, 70, 80, 80, 90, 90], [2, 3]))) error stop 80

        res = eoshift(a, -5, boundary=b1, dim=1)
        if (any(res /= reshape([70, 70, 80, 80, 90, 90], [2, 3]))) error stop 81

        res = eoshift(a, 10, boundary=b2, dim=2)
        if (any(res /= reshape([11, 22, 11, 22, 11, 22], [2, 3]))) error stop 82

        res = eoshift(a, -10, boundary=b2, dim=2)
        if (any(res /= reshape([11, 22, 11, 22, 11, 22], [2, 3]))) error stop 83

        s1 = [5, -5, 1]
        res = eoshift(a, s1, boundary=b1, dim=1)
        if (any(res /= reshape([70, 70, 80, 80, 6, 90], [2, 3]))) error stop 84

        ! Rank-1 large shifts (#16934)
        v = [1, 2, 3]
        vr = eoshift(v, 5)
        if (any(vr /= [0, 0, 0])) error stop 85
        vr = eoshift(v, -4)
        if (any(vr /= [0, 0, 0])) error stop 86

        ! Non-default integer(8) shift kind
        s8 = 1_8
        res = eoshift(a, s8, boundary=b1, dim=1)
        if (any(res /= reshape([2, 70, 4, 80, 6, 90], [2, 3]))) error stop 87
        s8 = 10000000000_8
        res = eoshift(a, s8, boundary=b1, dim=1)
        if (any(res /= reshape([70, 70, 80, 80, 90, 90], [2, 3]))) error stop 88
    end subroutine

    subroutine test_types()
        logical :: la(2, 2), lr(2, 2), lb(2)
        character(len=3) :: ca(2, 2), cr(2, 2), cb(2)
        character(len=:), allocatable :: da(:, :), db(:), dr(:, :)
        type :: pair_t
            integer :: x
        end type
        type(pair_t) :: ta(2, 2), tr(2, 2), tb(2)

        la = reshape([.true., .false., .false., .true.], [2, 2])
        lb = [.true., .false.]
        lr = eoshift(la, 1, boundary=lb, dim=1)
        if (any(lr .neqv. reshape([.false., .true., .true., .false.], [2, 2]))) error stop 90

        ca = reshape(["aa ", "bb ", "cc ", "dd "], [2, 2])
        cb = ["xx ", "yy "]
        cr = eoshift(ca, -1, boundary=cb, dim=2)
        if (cr(1, 1) /= "xx " .or. cr(2, 1) /= "yy ") error stop 91
        if (cr(1, 2) /= "aa " .or. cr(2, 2) /= "bb ") error stop 92

        allocate(character(len=3) :: da(2, 2), db(2), dr(2, 2))
        da = ca
        db = cb
        dr = eoshift(da, -1, boundary=db, dim=2)
        if (dr(1, 1) /= "xx " .or. dr(2, 1) /= "yy ") error stop 93
        if (dr(1, 2) /= "aa " .or. dr(2, 2) /= "bb ") error stop 94

        ta = reshape([pair_t(1), pair_t(2), pair_t(3), pair_t(4)], [2, 2])
        tb = [pair_t(9), pair_t(8)]
        tr = eoshift(ta, 1, boundary=tb, dim=1)
        if (tr(1, 1)%x /= 2 .or. tr(2, 1)%x /= 9) error stop 95
        if (tr(1, 2)%x /= 4 .or. tr(2, 2)%x /= 8) error stop 96
    end subroutine

    subroutine test_runtime_dim()
        integer :: a(2, 2), res(2, 2), b(2), s(2), d
        a = reshape([1, 2, 3, 4], [2, 2])
        b = [90, 80]
        s = [1, -1]

        d = 1
        res = eoshift(a, 1, boundary=b, dim=d)
        if (any(res /= reshape([2, 90, 4, 80], [2, 2]))) error stop 100

        d = 2
        res = eoshift(a, -1, boundary=b, dim=d)
        if (any(res /= reshape([90, 80, 1, 2], [2, 2]))) error stop 101

        d = 2
        res = eoshift(a, s, boundary=b, dim=d)
        if (any(res /= reshape([3, 80, 90, 2], [2, 2]))) error stop 102
    end subroutine

    subroutine test_constant_fold()
        integer, parameter :: a(2, 2) = reshape([1, 2, 3, 4], [2, 2])
        integer, parameter :: b(2) = [90, 80]
        integer, parameter :: r1(2, 2) = eoshift(a, 1, boundary=b, dim=1)
        integer, parameter :: r2(2, 2) = eoshift(a, -1, boundary=b, dim=2)
        if (any(r1 /= reshape([2, 90, 4, 80], [2, 2]))) error stop 110
        if (any(r2 /= reshape([90, 80, 1, 2], [2, 2]))) error stop 111
    end subroutine

end program
