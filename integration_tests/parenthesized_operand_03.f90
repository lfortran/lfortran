! `+x` is an operation: a dummy argument has its value, not the variable `x`,
! which can change during the call.
module parenthesized_operand_03_mod
    implicit none
    integer :: i = 4, a(3) = [1, 2, 3]
    real :: r = 2.5
    complex :: z = (1.0, 2.0)
contains
    integer function f_integer(x)
        integer, intent(in) :: x
        i = -1
        f_integer = x
        i = 4
    end function

    real function f_real(x)
        real, intent(in) :: x
        r = -1
        f_real = x
        r = 2.5
    end function

    complex function f_complex(x)
        complex, intent(in) :: x
        z = -1
        f_complex = x
        z = (1.0, 2.0)
    end function

    integer function f_array(x)
        integer, intent(in) :: x(:)
        a = -1
        f_array = sum(x)
        a = [1, 2, 3]
    end function
end module

program parenthesized_operand_03
    use parenthesized_operand_03_mod
    implicit none
    if (f_integer(+i) /= 4) error stop 1
    if (f_integer(+(+i)) /= 4) error stop 2
    if (f_integer(+a(2) + (+i)) /= 6) error stop 3
    if (f_real(+r) /= 2.5) error stop 4
    if (f_complex(+z) /= (1.0, 2.0)) error stop 5
    if (f_array(+a) /= 6) error stop 6
    if (f_array(+a(1:3:2)) /= 4) error stop 7
    print *, "ok"
end program
