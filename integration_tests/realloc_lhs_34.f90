program realloc_lhs_34
    ! An allocatable array with a vector subscript is not reallocated by
    ! intrinsic assignment, only its selected elements are defined
    implicit none
    type :: t
        integer, allocatable :: v(:)
    end type
    integer, allocatable :: a(:), c(:, :)
    integer :: i(2), b(2)
    type(t) :: x

    i = [1, 3]
    b = [5, 6]

    allocate(a(3))
    a = 0
    a(i) = a(i) + 1
    if (size(a) /= 3) error stop
    if (any(a /= [1, 0, 1])) error stop

    a(i(1:2)) = a(i(1:2)) * 2
    if (size(a) /= 3) error stop
    if (any(a /= [2, 0, 2])) error stop

    a(i) = b + 1
    if (size(a) /= 3) error stop
    if (any(a /= [6, 0, 7])) error stop

    a(i) = 2*[1, 2]
    if (size(a) /= 3) error stop
    if (any(a /= [2, 0, 4])) error stop

    allocate(c(3, 2))
    c = 0
    c(i, 1) = c(i, 1) + 1
    if (any(shape(c) /= [3, 2])) error stop
    if (any(c(:, 1) /= [1, 0, 1])) error stop
    if (any(c(:, 2) /= 0)) error stop

    c(i, [2, 1]) = c(i, [2, 1]) + 3
    if (any(shape(c) /= [3, 2])) error stop
    if (any(c(:, 1) /= [4, 0, 4])) error stop
    if (any(c(:, 2) /= [3, 0, 3])) error stop

    allocate(x%v(3))
    x%v = 0
    x%v(i) = x%v(i) + 1
    if (size(x%v) /= 3) error stop
    if (any(x%v /= [1, 0, 1])) error stop

    print *, "PASS"
end program realloc_lhs_34
