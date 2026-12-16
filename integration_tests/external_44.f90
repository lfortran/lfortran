! External functions named exp, sqrt, and abs must not replace the
! corresponding intrinsics in other program units of the same file (issue #19472).
module external_44_m
    implicit none (type, external)
contains
    real(8) function f_exp(x)
        real(8), intent(in) :: x
        f_exp = exp(x)
    end function f_exp

    real(8) function f_sqrt(x)
        real(8), intent(in) :: x
        f_sqrt = sqrt(x)
    end function f_sqrt

    real(8) function f_abs(x)
        real(8), intent(in) :: x
        f_abs = abs(x)
    end function f_abs
end module external_44_m

integer function exp(i)
    implicit none
    integer, intent(in) :: i
    exp = i + 41
end function exp

integer function sqrt(i)
    implicit none
    integer, intent(in) :: i
    sqrt = i + 41
end function sqrt

integer function abs(i)
    implicit none
    integer, intent(in) :: i
    abs = i + 41
end function abs

program external_44
    use external_44_m, only: f_exp, f_sqrt, f_abs
    implicit none
    interface
        integer function exp(i)
            integer, intent(in) :: i
        end function exp
        integer function sqrt(i)
            integer, intent(in) :: i
        end function sqrt
        integer function abs(i)
            integer, intent(in) :: i
        end function abs
    end interface

    if (exp(1) /= 42) error stop 1
    if (sqrt(1) /= 42) error stop 2
    if (abs(1) /= 42) error stop 3
    if (f_abs(f_exp(1.0d0) - 2.718281828459045d0) > 1.0d-12) error stop 4
    if (f_abs(f_sqrt(4.0d0) - 2.0d0) > 1.0d-12) error stop 5
    if (f_abs(f_abs(-3.5d0) - 3.5d0) > 1.0d-12) error stop 6

    print *, "ok"
end program external_44
