! GNU extension: the bound of a dummy array is a variable that a later type
! declaration and COMMON statement declare. Such a bound is not a dummy
! argument itself.
module common_forward_bound_01_mod
    implicit none
contains
    subroutine scale(m, a, factor)
        ! `rows` is in a common block, `m` is a dummy argument
        real(8), intent(inout) :: a(rows, m)
        real(8), intent(in), optional :: factor
        integer, intent(in) :: m
        integer :: rows, unused
        common /shape_of_a/ rows, unused
        if (size(a, 1) /= rows) error stop 1
        if (size(a, 2) /= m) error stop 2
        if (present(factor)) a = a * factor
        rows = rows - 1
    end subroutine

    function total(v)
        real(8) :: v(2:rows + 1), total
        integer :: rows, unused
        common /shape_of_a/ rows, unused
        if (ubound(v, 1) /= rows + 1) error stop 8
        total = sum(v)
    end function
end module

program common_forward_bound_01
    use common_forward_bound_01_mod, only: scale, total
    implicit none
    integer :: rows, unused
    common /shape_of_a/ rows, unused
    real(8) :: x(12)
    rows = 4
    unused = 77
    x = 1
    call scale(2, x, 3.0d0)
    if (rows /= 3 .or. unused /= 77) error stop 3
    if (any(x(:8) /= 3) .or. any(x(9:) /= 1)) error stop 4
    call scale(1, x)
    if (rows /= 2) error stop 5
    if (any(x(:8) /= 3)) error stop 6
    rows = 10
    if (total(x) /= 26) error stop 7
end program
