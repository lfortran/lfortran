module callback_10_mod
    implicit none
contains
    function apply_sub(x, s) result(r)
        interface
            subroutine s(y)
                real, intent(inout) :: y(:)
            end subroutine
        end interface
        real, intent(in) :: x(:)
        real :: r(size(x))
        r = x
        call s(r)
    end function

    subroutine double_vals(y)
        real, intent(inout) :: y(:)
        y = 2.0 * y
    end subroutine

    function apply_array_fn(x, fn) result(r)
        interface
            function fn(y) result(res)
                real, intent(in) :: y(:)
                real :: res(size(y))
            end function
        end interface
        real, intent(in) :: x(:)
        real :: r(size(x))
        r = fn(x)
    end function

    function add_one(y) result(res)
        real, intent(in) :: y(:)
        real :: res(size(y))
        res = y + 1.0
    end function
end module

program callback_10
    use callback_10_mod
    implicit none
    real :: a(3), b(3)
    integer :: c(1)

    a = [1.0, 2.0, 3.0]
    b = apply_sub(a, double_vals)
    if (any(abs(b - [2.0, 4.0, 6.0]) > 1.0e-6)) error stop

    b = apply_sub(a, double_vals) + 1.0
    if (any(abs(b - [3.0, 5.0, 7.0]) > 1.0e-6)) error stop

    b = apply_array_fn(a, add_one)
    if (any(abs(b - [2.0, 3.0, 4.0]) > 1.0e-6)) error stop

    c = internal_f(internal_g)
    if (c(1) /= 42) error stop
contains
    function internal_f(s) result(r)
        interface
            subroutine s(v)
                integer, intent(out) :: v
            end subroutine
        end interface
        integer :: r(1)
        call s(r(1))
    end function

    subroutine internal_g(v)
        integer, intent(out) :: v
        v = 42
    end subroutine
end program
