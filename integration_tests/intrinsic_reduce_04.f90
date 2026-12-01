! reduce without identity= starts from the first selected element, not from
! zero, so operations other than addition give the right result
module intrinsic_reduce_04_m
    implicit none
    type :: t
        integer :: n
    end type
contains
    pure integer function imul(x, y)
        integer, intent(in) :: x, y
        imul = x * y
    end function

    pure integer function imax(x, y)
        integer, intent(in) :: x, y
        imax = max(x, y)
    end function

    pure real function rmin(x, y)
        real, intent(in) :: x, y
        rmin = min(x, y)
    end function

    pure function tmul(x, y) result(r)
        type(t), intent(in) :: x, y
        type(t) :: r
        r%n = x%n * y%n
    end function
end module

program intrinsic_reduce_04
    use intrinsic_reduce_04_m
    implicit none
    integer :: ia(3), neg(3), grid(2, 3), k
    integer :: col(3), row(2)
    real :: ra(4), r
    logical :: keep(2, 3)
    type(t) :: ta(3), s

    ia = [2, 3, 4]
    k = reduce(ia, imul)
    if (k /= 24) error stop 1
    k = reduce(ia, imul, mask=[.true., .false., .true.])
    if (k /= 8) error stop 2

    neg = [-3, -1, -2]
    k = reduce(neg, imax)
    if (k /= -1) error stop 3

    ra = [5.0, 2.5, 7.0, 3.0]
    r = reduce(ra, rmin)
    if (abs(r - 2.5) > 1e-6) error stop 4

    ta%n = ia
    s = reduce(ta, tmul)
    if (s%n /= 24) error stop 5

    grid = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    col = reduce(grid, imul, 1)
    if (any(col /= [2, 12, 30])) error stop 6
    row = reduce(grid, imul, dim=2)
    if (any(row /= [15, 48])) error stop 7

    keep = grid /= 4
    col = reduce(grid, imul, 1, mask=keep)
    if (any(col /= [2, 3, 30])) error stop 8
    row = reduce(grid, imul, dim=2, mask=keep)
    if (any(row /= [15, 12])) error stop 9

    k = reduce(grid, imul)
    if (k /= 720) error stop 10
    print *, k, col, row, s%n
end program
