! reduce with identity=: the result is identity when no element is selected,
! and identity is not used otherwise
module intrinsic_reduce_05_m
    implicit none
    type :: t
        integer :: n
    end type
contains
    pure integer function iadd(x, y)
        integer, intent(in) :: x, y
        iadd = x + y
    end function

    pure integer function imul(x, y)
        integer, intent(in) :: x, y
        imul = x * y
    end function

    pure function tadd(x, y) result(r)
        type(t), intent(in) :: x, y
        type(t) :: r
        r%n = x%n + y%n
    end function
end module

program intrinsic_reduce_05
    use intrinsic_reduce_05_m
    implicit none
    integer :: arr(3), grid(2, 3), k
    integer :: col(3), row(2)
    logical :: none(3), keep(2, 3)
    type(t) :: ta(3), s

    ta%n = [1, 2, 3]
    s = reduce(ta, tadd, identity=t(0))
    if (s%n /= 6) error stop 1
    s = reduce(ta, tadd, mask=[.true., .false., .true.], identity=t(0))
    if (s%n /= 4) error stop 2
    none = .false.
    s = reduce(ta, tadd, mask=none, identity=t(-7))
    if (s%n /= -7) error stop 3

    arr = [1, 2, 3]
    k = reduce(arr, iadd, identity=0)
    if (k /= 6) error stop 4
    k = reduce(arr, iadd, identity=100)
    if (k /= 6) error stop 5
    k = reduce(arr, imul, mask=arr /= 2, identity=1)
    if (k /= 3) error stop 6
    k = reduce(arr, iadd, mask=none, identity=-5)
    if (k /= -5) error stop 7
    k = reduce(arr, iadd, identity=0, ordered=.true.)
    if (k /= 6) error stop 8
    k = reduce(identity=9, operation=iadd, array=arr, mask=none)
    if (k /= 9) error stop 9

    grid = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    keep = reshape([.true., .false., .false., .false., .true., .true.], [2, 3])
    col = reduce(grid, iadd, 1, identity=0)
    if (any(col /= [3, 7, 11])) error stop 10
    row = reduce(grid, imul, dim=2, identity=1)
    if (any(row /= [15, 48])) error stop 11
    col = reduce(grid, iadd, 1, keep, -1)
    if (any(col /= [1, -1, 11])) error stop 12
    row = reduce(grid, iadd, dim=2, mask=keep, identity=-1)
    if (any(row /= [6, 6])) error stop 13
    col = reduce(grid, iadd, 1, keep, -1, .true.)
    if (any(col /= [1, -1, 11])) error stop 14
    print *, s%n, k, col, row
end program
