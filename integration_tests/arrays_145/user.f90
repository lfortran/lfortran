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

    subroutine check_sizes()
        if (size(ones()) /= 4) error stop 2
        if (size(twos()) /= 5) error stop 3
        if (abs(sum(ones() + 1) - 8.0d0) > 1.0d-12) error stop 4
        if (abs(sum(twos() + 1) - 15.0d0) > 1.0d-12) error stop 5
    end subroutine check_sizes

end module arrays_145_user
