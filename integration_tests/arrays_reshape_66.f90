program arrays_reshape_66
    ! reshape of a constant source with an order= known only at run time (#14262)
    implicit none
    type :: arrays_reshape_66_t
        integer :: i
    end type arrays_reshape_66_t
    integer, parameter :: s(4) = [1, 2, 3, 4]
    integer, parameter :: s3(8) = [1, 2, 3, 4, 5, 6, 7, 8]
    real, parameter :: r(4) = [1.0, 2.0, 3.0, 4.0]
    logical, parameter :: l(4) = [.true., .true., .false., .false.]
    character(len=2), parameter :: cs(4) = ['ab', 'cd', 'ef', 'gh']
    type(arrays_reshape_66_t), parameter :: ts(4) = [arrays_reshape_66_t(1), &
        arrays_reshape_66_t(2), arrays_reshape_66_t(3), arrays_reshape_66_t(4)]
    integer :: o(2), o3(3), b(2,2), c(2,2), b3(2,2,2)
    real :: rb(2,2)
    logical :: lb(2,2)
    character(len=2) :: cb(2,2)
    type(arrays_reshape_66_t) :: tb(2,2)

    o = [2, 1]
    o3 = [3, 1, 2]

    b = reshape(s, [2, 2], order=o)
    if (any(b /= reshape([1, 3, 2, 4], [2, 2]))) error stop 1
    c = reshape([1, 2, 3, 4], [2, 2], order=o)
    if (any(c /= reshape([1, 3, 2, 4], [2, 2]))) error stop 2
    if (any(reshape(s, [2, 2], order=o) /= reshape([1, 3, 2, 4], [2, 2]))) error stop 3

    b3 = reshape(s3, [2, 2, 2], order=o3)
    if (any(b3 /= reshape([1, 3, 5, 7, 2, 4, 6, 8], [2, 2, 2]))) error stop 4

    rb = reshape(r, [2, 2], order=o)
    if (any(rb /= reshape([1.0, 3.0, 2.0, 4.0], [2, 2]))) error stop 5
    lb = reshape(l, [2, 2], order=o)
    if (any(lb .neqv. reshape([.true., .false., .true., .false.], [2, 2]))) error stop 6
    cb = reshape(cs, [2, 2], order=o)
    if (any(cb /= reshape(['ab', 'ef', 'cd', 'gh'], [2, 2]))) error stop 7
    tb = reshape(ts, [2, 2], order=o)
    if (any(tb%i /= reshape([1, 3, 2, 4], [2, 2]))) error stop 8

    call check_sub(o)
    if (any(order_fn(o) /= reshape([1, 3, 2, 4], [2, 2]))) error stop 10

    o = [1, 2]
    b = reshape(s, [2, 2], order=o)
    if (any(b /= reshape([1, 2, 3, 4], [2, 2]))) error stop 11
    print *, "ok"
contains
    subroutine check_sub(oo)
        integer, intent(in) :: oo(:)
        integer :: d(2,2)
        d = reshape(s, [2, 2], order=oo)
        if (any(d /= reshape([1, 3, 2, 4], [2, 2]))) error stop 9
    end subroutine check_sub

    function order_fn(oo) result(d)
        integer, intent(in) :: oo(2)
        integer :: d(2,2)
        d = reshape([1, 2, 3, 4], [2, 2], order=oo)
    end function order_fn
end program arrays_reshape_66
