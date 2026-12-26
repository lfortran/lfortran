! `(x)` as an operand of a defined operation is an expression: the dummy
! argument of its function keeps its value when `x` is defined during the call.
module parenthesized_operand_01_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    integer :: i = 1
    integer :: a(3) = [1, 2, 3]
    interface operator(.op.)
        module procedure op_integer, op_array, op_unary
    end interface
    interface assignment(=)
        module procedure assign_t
    end interface
contains
    subroutine define_all()
        i = -1
        a = -1
    end subroutine

    subroutine reset()
        i = 1
        a = [1, 2, 3]
    end subroutine

    integer function op_integer(l, r)
        integer, intent(in) :: l, r
        call define_all()
        op_integer = 10 * l + r
        call reset()
    end function

    integer function op_array(l, r)
        integer, intent(in) :: l(:), r
        call define_all()
        op_array = 10 * sum(l) + r
        call reset()
    end function

    integer function op_unary(l)
        integer, intent(in) :: l
        call define_all()
        op_unary = l
        call reset()
    end function

    subroutine assign_t(l, r)
        type(t), intent(out) :: l
        type(t), intent(in) :: r
        l%n = 0
        l%n = r%n + 1
    end subroutine
end module

program parenthesized_operand_01
    use parenthesized_operand_01_mod
    implicit none
    type(t) :: y

    if (((i) .op. 2) /= 12) error stop 1
    if ((2 .op. (i)) /= 21) error stop 2
    if (((a(2)) .op. (i)) /= 21) error stop 3
    if (((a) .op. 2) /= 62) error stop 4
    if (((a(2:)) .op. (a(1))) /= 51) error stop 5
    if (.op. (i) /= 1) error stop 6

    ! The value of a defined assignment needs no parentheses
    y%n = 3
    y = y
    if (y%n /= 4) error stop 7
    y = (y)
    if (y%n /= 5) error stop 8
    print *, "ok"
end program
