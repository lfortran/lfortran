! Scoping of type parameter names and PRIVATE components: a PRIVATE
! statement following the type-param-def-stmts, and type parameter names
! that hide a module variable, a module constant and a module function
! of the same name inside the type definition (R726, 7.5.3.1, 19.3.4,
! 19.5.1.4 item (3)).
module pdt_len_09_m
    implicit none
    integer :: n = 100
    integer, parameter :: m = 50

    type :: hidden(n)
        integer, len :: n
        private
        real :: data(n)
    end type

    ! Inside this definition "n" and "m" are the type parameters.
    type :: shadow(n, m)
        integer, len :: n, m
        integer :: a(n)
        integer :: b(m, n)
        character(len=m) :: s
    end type

    type :: shadow_fn(f)
        integer, len :: f
        integer :: c(f)
    end type
contains
    integer function f()
        f = 42
    end function

    integer function hidden_size(h)
        type(hidden(*)), intent(in) :: h
        hidden_size = size(h%data)
    end function

    subroutine hidden_set(h, val)
        type(hidden(*)), intent(inout) :: h
        real, intent(in) :: val
        h%data = val
    end subroutine

    real function hidden_sum(h)
        type(hidden(*)), intent(in) :: h
        hidden_sum = sum(h%data)
    end function
end module

program pdt_len_09
    use pdt_len_09_m
    implicit none
    type(hidden(3)) :: h
    type(shadow(2, 3)) :: s
    type(shadow_fn(5)) :: sf

    if (h%n /= 3) error stop "h%n"
    if (hidden_size(h) /= 3) error stop "hidden_size"
    call hidden_set(h, 2.0)
    if (hidden_sum(h) /= 6.0) error stop "hidden_sum"

    if (s%n /= 2 .or. s%m /= 3) error stop "shadow params"
    if (size(s%a) /= 2) error stop "a must use the param n, not the module variable"
    if (any(shape(s%b) /= [3, 2])) error stop "b must use the params, not the module constant"
    if (len(s%s) /= 3) error stop "s must use the param m"
    if (n /= 100 .or. m /= 50) error stop "module entities unchanged"

    if (sf%f /= 5 .or. size(sf%c) /= 5) error stop "c must use the param f"
    if (f() /= 42) error stop "module function f still callable"

    print *, "ok"
end program
