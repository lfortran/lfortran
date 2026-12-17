! An interface block must not reset the implicit typing rules of the scope
! that contains it (#20855): implicitly typed dummies, DIMENSION and COMMON
! entities declared after the interface block keep the host's rules.
module implicit_typing_28_mod
contains
    subroutine ms(n)
        interface
            subroutine g(a)
            end subroutine
        end interface
        dimension x(2)
        n = 7
        x = 5
        call g(x(2))
        if (x(1) /= 5 .or. x(2) /= 2) error stop
    end subroutine
end module

subroutine g(a)
    a = 2
end subroutine

real function h(b)
    h = 2*b
end function

subroutine s(n)
    interface
        subroutine g(a)
        end subroutine
    end interface
    dimension x(2)
    common /c/ y(2)
    n = 1
    x = 3
    y = 4
    call g(x(1))
    if (x(1) /= 2 .or. x(2) /= 3) error stop
end subroutine

double precision function f(d)
    implicit double precision (d)
    interface
        real function h(b)
        end function
    end interface
    dimension dd(2)
    dd = d
    dd(2) = dd(2) + 1.0d-10
    f = h(real(dd(1))) + dd(2)
end function

program implicit_typing_28
    use implicit_typing_28_mod, only: ms
    interface
        subroutine s(n)
        end subroutine
        double precision function f(d)
            implicit double precision (d)
        end function
    end interface
    dimension z(3)
    common /c/ y(2)
    z = 1.5
    call s(k)
    if (k /= 1) error stop
    if (y(1) /= 4 .or. y(2) /= 4) error stop
    if (abs(z(3) - 1.5) > 1e-6) error stop
    if (abs(f(1.5d0) - (4.5d0 + 1.0d-10)) > 1.0d-14) error stop
    call ms(j)
    if (j /= 7) error stop
    print *, k, y, z, j
end program
