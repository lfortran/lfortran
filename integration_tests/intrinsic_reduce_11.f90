! reduce with a logical(1) or logical(8) mask
program intrinsic_reduce_11
    implicit none
    integer :: a(4), g(2, 3), k, r(3)
    logical(1) :: m1(4), g1(2, 3)
    logical(8) :: m8(4)
    a = [1, 2, 3, 4]
    m1 = a > 2
    m8 = a < 3
    k = reduce(a, add, mask=m1)
    if (k /= 7) error stop 1
    k = reduce(a, add, mask=m8)
    if (k /= 3) error stop 2
    k = reduce(a, add, mask=m1, identity=0)
    if (k /= 7) error stop 3
    k = reduce(a, add, mask=m8, identity=0)
    if (k /= 3) error stop 4
    k = reduce(a, add, mask=m1 .and. a > 9, identity=-1)
    if (k /= -1) error stop 5
    g = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    g1 = g /= 3
    r = reduce(g, add, 1, g1)
    if (any(r /= [3, 4, 11])) error stop 6
    r = reduce(g, add, dim=1, mask=g1, identity=0)
    if (any(r /= [3, 4, 11])) error stop 7
    print *, k, r
contains
    pure integer function add(x, y)
        integer, intent(in) :: x, y
        add = x + y
    end function
end program
