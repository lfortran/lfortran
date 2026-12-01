program arrays_reshape_67
    ! reshape with order= deep copies derived-type elements: each result
    ! element owns its components, also with pad= (#14262)
    implicit none
    type :: arrays_reshape_67_t
        integer :: i
        character(len=2) :: c
    end type arrays_reshape_67_t
    type :: arrays_reshape_67_a
        integer, allocatable :: a(:)
    end type arrays_reshape_67_a
    type(arrays_reshape_67_t), parameter :: ts(4) = [arrays_reshape_67_t(1, 'a'), &
        arrays_reshape_67_t(2, 'b'), arrays_reshape_67_t(3, 'c'), arrays_reshape_67_t(4, 'd')]
    type(arrays_reshape_67_t) :: tv(4), tb(2,2), tp(2,3)
    type(arrays_reshape_67_a) :: av(4), ab(2,2), ap(2,3), pad(1)
    type(arrays_reshape_67_a), allocatable :: avd(:)
    integer :: o(2), i

    o = [2, 1]
    tb = reshape(ts, [2, 2], order=o)
    if (any(tb%i /= reshape([1, 3, 2, 4], [2, 2]))) error stop 1
    if (any(tb%c /= reshape(['a ', 'c ', 'b ', 'd '], [2, 2]))) error stop 2

    tp = reshape(ts, [2, 3], pad=[arrays_reshape_67_t(0, 'z')], order=o)
    if (any(tp%i /= reshape([1, 4, 2, 0, 3, 0], [2, 3]))) error stop 3
    if (any(tp%c /= reshape(['a ', 'd ', 'b ', 'z ', 'c ', 'z '], [2, 3]))) error stop 4

    tv = ts
    tb = reshape(tv, [2, 2], pad=[arrays_reshape_67_t(0, 'z')], order=o)
    if (any(tb%i /= reshape([1, 3, 2, 4], [2, 2]))) error stop 5

    do i = 1, 4
        allocate(av(i)%a(1))
        av(i)%a(1) = i
    end do
    ab = reshape(av, [2, 2], order=o)
    ab(2,1)%a(1) = 99
    if (av(3)%a(1) /= 3) error stop 6
    if (ab(1,1)%a(1) /= 1 .or. ab(2,1)%a(1) /= 99) error stop 7
    if (ab(1,2)%a(1) /= 2 .or. ab(2,2)%a(1) /= 4) error stop 8

    allocate(pad(1)%a(1))
    pad(1)%a(1) = 0
    ap = reshape(av, [2, 3], pad=pad, order=o)
    ap(2,1)%a(1) = 99
    if (av(4)%a(1) /= 4) error stop 9
    if (ap(1,1)%a(1) /= 1 .or. ap(2,1)%a(1) /= 99) error stop 10
    if (ap(1,2)%a(1) /= 2 .or. ap(2,2)%a(1) /= 0) error stop 11
    if (ap(1,3)%a(1) /= 3 .or. ap(2,3)%a(1) /= 0) error stop 12

    ! assigning again frees what the target elements held before
    allocate(avd(4))
    do i = 1, 3
        ab = reshape(av, [2, 2], order=o)
        avd = av
        ab = reshape(avd, [2, 2], order=o)
    end do
    if (ab(2,1)%a(1) /= 3 .or. ab(1,2)%a(1) /= 2) error stop 13
    print *, "ok"
end program arrays_reshape_67
