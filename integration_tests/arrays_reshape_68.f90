program arrays_reshape_68
    ! reshape with both pad= and order= puts the pad elements where
    ! order sends them (#14260, #14262)
    implicit none
    integer, parameter :: s(4) = [1, 2, 3, 4]
    integer :: x(4), o(2), p(2), r(2,3), q(3,3), i
    real :: y(4), ry(2,3)

    o = [2, 1]
    p = [9, 8]
    x = [1, 2, 3, 4]
    y = [1.0, 2.0, 3.0, 4.0]

    r = reshape(x, [2, 3], order=[2, 1], pad=[0])
    if (any(r /= reshape([1, 4, 2, 0, 3, 0], [2, 3]))) error stop 1
    r = reshape(x, [2, 3], order=o, pad=[0])
    if (any(r /= reshape([1, 4, 2, 0, 3, 0], [2, 3]))) error stop 2
    r = reshape([(i, i=1,4)], [2, 3], order=[2, 1], pad=[0])
    if (any(r /= reshape([1, 4, 2, 0, 3, 0], [2, 3]))) error stop 3
    q = reshape([(i, i=1,6)], [3, 3], pad=[0, -1], order=[2, 1])
    if (any(q /= reshape([1, 4, 0, 2, 5, -1, 3, 6, 0], [3, 3]))) error stop 4
    q = reshape([(i, i=1,6)], [3, 3], pad=[0, -1])
    if (any(q /= reshape([1, 2, 3, 4, 5, 6, 0, -1, 0], [3, 3]))) error stop 5

    r = reshape(s, [2, 3], pad=[9, 8], order=o)
    if (any(r /= reshape([1, 4, 2, 9, 3, 8], [2, 3]))) error stop 6
    r = reshape(s, [2, 3], pad=p, order=[2, 1])
    if (any(r /= reshape([1, 4, 2, 9, 3, 8], [2, 3]))) error stop 7
    r = reshape(x, [2, 3], pad=p, order=o)
    if (any(r /= reshape([1, 4, 2, 9, 3, 8], [2, 3]))) error stop 8

    ry = reshape(y, [2, 3], pad=[0.5], order=o)
    if (any(ry /= reshape([1.0, 4.0, 2.0, 0.5, 3.0, 0.5], [2, 3]))) error stop 9
    print *, "ok"
end program arrays_reshape_68
