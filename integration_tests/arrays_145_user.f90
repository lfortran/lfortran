module arrays_145_user
    use arrays_145_defs, only: n, m
    use arrays_145_spec
    implicit none
contains

    real(8) function total(x)
        real(8), intent(in) :: x(n)
        real(8) :: y(m, n)
        call evaluate(x, y)
        total = sum(y)
    end function total

end module arrays_145_user
