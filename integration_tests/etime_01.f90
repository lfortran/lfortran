! ETIME is a GNU extension. Test both function and subroutine forms.
program etime_01
    implicit none
    type :: pair_t
        integer :: id
        real(4) :: y
    end type
    type(pair_t) :: w(2)
    real(4) :: tarray(2), res, res2, b(2), aliased(3)
    real(4), allocatable :: a(:)
    real(4) :: big(4)
    real(4) :: shifted(0:1)
    real(8) :: acc
    integer :: i

    ! Function form with fixed-size array
    tarray = -1.0
    res = etime(tarray)
    if (res < 0.0) error stop 1
    if (tarray(1) < 0.0 .or. tarray(2) < 0.0) error stop 2
    if (abs(res - (tarray(1) + tarray(2))) > 1.0e-5) error stop 3

    ! Do a little work and check monotonicity
    acc = 0.0d0
    do i = 1, 100000
        acc = acc + sin(dble(i))
    end do
    if (acc == 1.0d30) print *, acc

    ! Function form with allocatable array
    allocate(a(2))
    a = -1.0
    res2 = etime(a)
    if (res2 < 0.0 .or. res2 + 1.0e-5 < res) error stop 4
    if (a(1) < 0.0 .or. a(2) < 0.0) error stop 5
    if (abs(res2 - (a(1) + a(2))) > 1.0e-5) error stop 6
    deallocate(a)

    ! Function form with array section
    big = -9.0
    res = etime(big(2:3))
    if (res < 0.0) error stop 7
    if (big(1) /= -9.0 .or. big(4) /= -9.0) error stop 8
    if (big(2) < 0.0 .or. big(3) < 0.0) error stop 9
    if (abs(res - (big(2) + big(3))) > 1.0e-5) error stop 10

    ! Function form with non-1 lower bound
    shifted = -1.0
    res = etime(shifted)
    if (res < 0.0) error stop 11
    if (shifted(0) < 0.0 .or. shifted(1) < 0.0) error stop 12
    if (abs(res - (shifted(0) + shifted(1))) > 1.0e-5) error stop 13

    ! Broadcast scalar result onto array LHS
    tarray = -1.0
    b = -2.0
    b = etime(tarray)
    if (tarray(1) < 0.0 .or. tarray(2) < 0.0) error stop 29
    if (abs(b(1) - (tarray(1) + tarray(2))) > 1.0e-5) error stop 30
    if (abs(b(2) - b(1)) > 1.0e-5) error stop 31

    ! Strided struct designator argument (subroutine form; function form tested in etime_03)
    w(1) = pair_t(1, -1.0)
    w(2) = pair_t(2, -1.0)
    call etime(w%y, res)
    if (res < 0.0) error stop 32
    if (w(1)%y < 0.0 .or. w(2)%y < 0.0) error stop 33
    if (abs(res - (w(1)%y + w(2)%y)) > 1.0e-5) error stop 34
    if (w(1)%id /= 1 .or. w(2)%id /= 2) error stop 35

    ! LHS-aliased array section argument
    aliased = -1.0
    aliased(1:1) = etime(aliased(2:3))
    if (aliased(1) < 0.0) error stop 36
    if (aliased(2) < 0.0 .or. aliased(3) < 0.0) error stop 37
    if (abs(aliased(1) - (aliased(2) + aliased(3))) > 1.0e-5) error stop 38

    call test_typed_intrinsic()
    call test_subroutine_form()
    print *, "ok"

contains

    subroutine test_typed_intrinsic()
        real(4) :: etime
        intrinsic :: etime
        real(4), allocatable :: ta(:)
        real(4) :: t
        allocate(ta(2))
        ta = -1.0
        t = etime(ta)
        if (t < 0.0) error stop 14
        if (ta(1) < 0.0 .or. ta(2) < 0.0) error stop 15
        if (abs(t - (ta(1) + ta(2))) > 1.0e-5) error stop 16
        deallocate(ta)
    end subroutine

    subroutine test_subroutine_form()
        real(4) :: ta(2), r
        real(4), allocatable :: aa(:)

        ! Fixed-size array
        ta = -1.0
        r = -1.0
        call etime(ta, r)
        if (r < 0.0) error stop 17
        if (ta(1) < 0.0 .or. ta(2) < 0.0) error stop 18
        if (abs(r - (ta(1) + ta(2))) > 1.0e-5) error stop 19

        ! Keyword arguments
        ta = -1.0
        r = -1.0
        call etime(values=ta, time=r)
        if (r < 0.0) error stop 20
        if (ta(1) < 0.0 .or. ta(2) < 0.0) error stop 21
        if (abs(r - (ta(1) + ta(2))) > 1.0e-5) error stop 22

        ! Allocatable array
        allocate(aa(2))
        aa = -1.0
        r = -1.0
        call etime(aa, r)
        if (r < 0.0) error stop 23
        if (aa(1) < 0.0 .or. aa(2) < 0.0) error stop 24
        if (abs(r - (aa(1) + aa(2))) > 1.0e-5) error stop 25

        ! Assumed-shape dummy argument
        call test_assumed_shape(aa)
        deallocate(aa)
    end subroutine

    subroutine test_assumed_shape(arr)
        real(4), intent(out) :: arr(:)
        real(4) :: r
        arr = -1.0
        r = -1.0
        call etime(arr, r)
        if (r < 0.0) error stop 26
        if (arr(1) < 0.0 .or. arr(2) < 0.0) error stop 27
        if (abs(r - (arr(1) + arr(2))) > 1.0e-5) error stop 28
    end subroutine

end program
