! reduce with a scalar mask, which is conformable with any array
program intrinsic_reduce_07
    implicit none
    integer :: a(3), grid(2, 3), k, row(2)
    logical :: on
    logical(1) :: m1(3)
    a = [2, 3, 4]
    grid = reshape([1, 2, 3, 4, 5, 6], [2, 3])

    k = reduce(a, add, mask=.false., identity=5)
    if (k /= 5) error stop 1
    k = reduce(a, add, mask=.true., identity=5)
    if (k /= 9) error stop 2
    on = .true.
    k = reduce(a, add, mask=on, identity=0)
    if (k /= 9) error stop 3
    on = .false.
    k = reduce(a, add, on, -1)
    if (k /= -1) error stop 4
    row = reduce(grid, add, 2, on, -2)
    if (any(row /= [-2, -2])) error stop 5
    on = .true.
    row = reduce(grid, add, dim=2, mask=on)
    if (any(row /= [9, 12])) error stop 6
    k = reduce(a, add, mask=[.true., .false., .true.], identity=0)
    if (k /= 6) error stop 7
    m1 = a > 2
    k = reduce(a, add, m1)
    if (k /= 7) error stop 8
    k = reduce(a, add, m1, 0)
    if (k /= 7) error stop 9
    print *, k, row
contains
    pure integer function add(x, y)
        integer, intent(in) :: x, y
        add = x + y
    end function
end program
