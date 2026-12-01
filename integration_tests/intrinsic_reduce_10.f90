! reduce with identity= and mask= in the Fortran source that LFortran
! generates (the fortran label)
program intrinsic_reduce_10
    implicit none
    integer :: a(3), g(2, 2), k, r(2)
    a = [1, 2, 3]
    g = reshape([1, 2, 3, 4], [2, 2])
    k = reduce(a, add, identity=5)
    if (k /= 6) error stop 1
    r = reduce(g, add, 1, identity=7)
    if (any(r /= [3, 7])) error stop 2
    k = reduce(a, add, mask=a > 1, identity=0)
    if (k /= 5) error stop 3
    r = reduce(g, add, dim=2, mask=g > 3, identity=-1)
    if (any(r /= [-1, 4])) error stop 4
    k = reduce(a, add, mask=a > 3, identity=9)
    if (k /= 9) error stop 5
    print *, k, r
contains
    pure integer function add(x, y)
        integer, intent(in) :: x, y
        add = x + y
    end function
end program
