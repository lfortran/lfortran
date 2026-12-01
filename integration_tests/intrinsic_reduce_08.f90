! reduce of derived types named like the dummy arguments of the helper
! function that implements reduce
module intrinsic_reduce_08_m
    implicit none
    type :: array
        integer :: n
    end type
    type :: mask
        integer :: n
    end type
    type :: result
        integer :: n
    end type
    type :: identity
        integer :: n
    end type
contains
    pure function aadd(x, y) result(r)
        type(array), intent(in) :: x, y
        type(array) :: r
        r%n = x%n + y%n
    end function

    pure function madd(x, y) result(r)
        type(mask), intent(in) :: x, y
        type(mask) :: r
        r%n = x%n + y%n
    end function

    pure function radd(x, y) result(r)
        type(result), intent(in) :: x, y
        type(result) :: r
        r%n = x%n + y%n
    end function

    pure function iadd(x, y) result(r)
        type(identity), intent(in) :: x, y
        type(identity) :: r
        r%n = x%n + y%n
    end function
end module

program intrinsic_reduce_08
    use intrinsic_reduce_08_m
    implicit none
    type(array) :: xa(3), sa
    type(mask) :: xm(3), sm
    type(result) :: xr(3), sr
    type(identity) :: xi(3), si

    xa%n = [1, 2, 3]
    sa = reduce(xa, aadd)
    if (sa%n /= 6) error stop 1

    xm%n = [1, 2, 3]
    sm = reduce(xm, madd, mask=xm%n > 1)
    if (sm%n /= 5) error stop 2

    xr%n = [1, 2, 3]
    sr = reduce(xr, radd)
    if (sr%n /= 6) error stop 3

    xi%n = [1, 2, 3]
    si = reduce(xi, iadd, identity=identity(0))
    if (si%n /= 6) error stop 4
    si = reduce(xi, iadd, mask=xi%n > 5, identity=identity(9))
    if (si%n /= 9) error stop 5
    print *, sa%n, sm%n, sr%n, si%n
end program
