! Dummy arguments and function results whose len is a non-constant
! specification expression (not assumed): type(t(m)) and type(t(n=2*m))
! with an integer dummy m or a use-associated variable that matches the
! actual (15.5.2.5, 10.1.11 (2), (4)), and functions whose result type is
! given in the FUNCTION statement by a host-associated variable (10.1.11 (4),
! 15.6.2.2) or in a result declaration by a dummy.
module pdt_len_27_m
    implicit none

    type :: poly(deg)
        integer, len :: deg
        real :: c(0:deg)
    end type

    integer :: deg_global = 0

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    real function evalp(p, m, x)
        integer, intent(in) :: m
        type(poly(m)), intent(in) :: p
        real, intent(in) :: x
        integer :: i
        if (p%deg /= m) error stop "evalp: deg"
        evalp = 0
        do i = m, 0, -1
            evalp = evalp * x + p%c(i)
        end do
    end function

    real function lead(p)
        type(poly(deg_global)), intent(in) :: p
        if (p%deg /= deg_global) error stop "lead: deg"
        lead = p%c(deg_global)
    end function

    type(poly(deg_global)) function monomial()
        monomial%c = 0
        monomial%c(deg_global) = 1
    end function

    function product_x(p, m) result(r)
        integer, intent(in) :: m
        type(poly(deg=m)), intent(in) :: p
        type(poly(deg=m + 1)) :: r
        r%c(0) = 0
        r%c(1:) = p%c
    end function

    subroutine square_into(p, m, q)
        integer, intent(in) :: m
        type(poly(m)), intent(in) :: p
        type(poly(deg=2*m)), intent(out) :: q
        integer :: i, j
        q%c = 0
        do i = 0, m
            do j = 0, m
                q%c(i + j) = q%c(i + j) + p%c(i) * p%c(j)
            end do
        end do
    end subroutine

    subroutine run(m)
        integer, intent(in) :: m
        type(poly(m)) :: p
        type(poly(2*m)) :: q
        p%c = 1
        if (abs(evalp(p, m, 2.0) - (2.0**(m + 1) - 1)) > 1e-3) error stop "run: evalp"
        call square_into(p, m, q)
        if (q%deg /= 2 * m) error stop "run: q%deg"
        if (abs(q%c(m) - (m + 1)) > 1e-6) error stop "run: q%c(m)"
        deg_global = m
        associate (r => monomial())
            if (r%deg /= m) error stop "run: monomial deg"
            if (abs(evalp(r, m, 3.0) - 3.0**m) > 1e-2) error stop "run: monomial value"
        end associate
        associate (r => product_x(p, m))
            if (r%deg /= m + 1) error stop "run: product_x deg"
            if (abs(r%c(0)) > 0 .or. abs(r%c(m + 1) - 1) > 1e-6) error stop "run: product_x c"
        end associate
    end subroutine

end module

program pdt_len_27
    use pdt_len_27_m
    implicit none
    type(poly(2)) :: p2
    p2%c = [1.0, 2.0, 3.0]
    if (abs(evalp(p2, 2, 1.0) - 6.0) > 1e-6) error stop "evalp(p2)"
    deg_global = 2
    if (abs(lead(p2) - 3.0) > 1e-6) error stop "lead(p2)"
    call run(rt(1))
    call run(rt(3))
    print *, "ok"
end program
