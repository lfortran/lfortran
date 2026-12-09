module modules_98_mod
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    implicit none
contains
    pure subroutine sub(x, y)
        real(8), intent(in) :: x(:)
        real(8), intent(out) :: y(size(x))
        y = 1.0d0
    end subroutine

    subroutine caller()
        real(8) :: y(2)
        call sub([ieee_value(0.0d0, ieee_quiet_nan), 0.0d0], y)
        if (any(abs(y - 1.0d0) > 1.0d-14)) error stop 1
    end subroutine
end module

program modules_98
    use modules_98_mod, only: caller
    implicit none
    call caller()
    print *, "ok"
end program
