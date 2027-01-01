! A constant subscript outside the bounds of an array is not a constraint
! violation: the subscript only has to be within the bounds when the reference
! is executed (F2023 9.5.3.1 p2). Such references in statements that are never
! executed, as in dimension-generic codes that compile 3-D-only branches into
! 2-D builds, compile with a warning (#20614).
module array_item_out_of_bounds_01_m
    implicit none
    integer, parameter :: ndim = 2
contains
    subroutine shift_z(x, n, z0)
        integer, intent(in) :: n
        real, intent(inout) :: x(n, ndim)
        real, intent(in) :: z0
        integer :: i
        if (ndim /= 3) return
        do i = 1, n
            x(i, 3) = x(i, 3) - z0
        end do
    end subroutine shift_z
end module array_item_out_of_bounds_01_m

program array_item_out_of_bounds_01
    use array_item_out_of_bounds_01_m, only: ndim, shift_z
    implicit none
    type :: t
        integer :: v(2)
    end type
    integer, parameter :: n = 2
    integer, parameter :: m(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    real, parameter :: a(2) = [1.0, 2.0]
    real :: x(n), y(n, n), z(0:1), w(4, ndim)
    character(len=3) :: c(2)
    type(t) :: s
    x = 1.0
    y = 2.0
    z = 3.0
    w = 4.0
    c = "abc"
    s%v = 5
    if (n == 3) x(3) = 5.0
    if (n == 3) then
        y(3, 1) = y(1, 3)
        z(2) = z(-1)
        c(3) = c(0)(1:2)
        s%v(3) = s%v(0)
        print *, a(3), m(3, 1), m(1, 0)
    end if
    call shift_z(w, 4, 0.5)
    if (any(x /= 1.0)) error stop 1
    if (any(y /= 2.0)) error stop 2
    if (any(z /= 3.0)) error stop 3
    if (any(w /= 4.0)) error stop 4
    if (any(c /= "abc")) error stop 5
    if (any(s%v /= 5)) error stop 6
    print *, x, y, z, c, s%v
end program array_item_out_of_bounds_01
