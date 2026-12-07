! Valid DIMENSION statements combined with IMPLICIT NONE and --implicit-typing (#19858).
module implicit_typing_26_mod
    implicit none
contains
    subroutine sub_dummy_dim_before_type(x)
        dimension x(3)
        integer :: x
        x = [10, 20, 30]
    end subroutine

    subroutine sub_host_implicit_none()
        dimension a(3)
        integer :: a
        integer :: b
        dimension b(3)
        a = [1, 2, 3]
        b = [4, 5, 6]
        if (sum(a) /= 6) error stop
        if (sum(b) /= 15) error stop
        call inner()
    contains
        subroutine inner()
            dimension y(2)
            real :: y
            y = [1.5, 2.5]
            if (abs(sum(y) - 4.0) > 1e-6) error stop
        end subroutine
    end subroutine
end module

subroutine sub_implicit_integer()
    implicit integer (a-z)
    dimension c(3)
    c = [2, 4, 6]
    if (sum(c) /= 12) error stop
end subroutine

subroutine sub_implicit_default()
    dimension d(3)
    d = [1.0, 2.0, 3.0]
    if (abs(sum(d) - 6.0) > 1e-6) error stop
end subroutine

program implicit_typing_26
    use implicit_typing_26_mod, only: sub_dummy_dim_before_type, sub_host_implicit_none
    implicit none
    dimension v(3)
    integer :: v

    call sub_dummy_dim_before_type(v)
    if (v(1) /= 10 .or. v(2) /= 20 .or. v(3) /= 30) error stop
    call sub_host_implicit_none()
    call sub_implicit_integer()
    call sub_implicit_default()
    print *, "ok"
end program
