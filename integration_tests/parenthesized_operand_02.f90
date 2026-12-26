! `(x)` as an operand of a defined operation is an expression: the dummy
! argument of its function keeps its value when `x` is defined during the call.
! Operands of derived type.
module parenthesized_operand_02_mod
    implicit none
    type :: t
        integer :: n = 0
    contains
        procedure :: concat_t
        generic :: operator(//) => concat_t
    end type
    integer :: i = 1
    type(t) :: x = t(5)
    interface operator(+)
        module procedure add_t
    end interface
    interface operator(-)
        module procedure minus_t
    end interface
    interface operator(==)
        module procedure equal_t
    end interface
    interface operator(.and.)
        module procedure and_t
    end interface
contains
    subroutine define_all()
        i = -1
        x%n = -1
    end subroutine

    subroutine reset()
        i = 1
        x%n = 5
    end subroutine

    integer function add_t(l, r)
        type(t), intent(in) :: l, r
        call define_all()
        add_t = 10 * l%n + r%n
        call reset()
    end function

    integer function minus_t(l)
        type(t), intent(in) :: l
        call define_all()
        minus_t = -l%n
        call reset()
    end function

    logical function equal_t(l, r)
        type(t), intent(in) :: l
        integer, intent(in) :: r
        call define_all()
        equal_t = l%n == r
        call reset()
    end function

    integer function and_t(l, r)
        type(t), intent(in) :: l, r
        call define_all()
        and_t = l%n + r%n
        call reset()
    end function

    integer function concat_t(l, r)
        class(t), intent(in) :: l
        integer, intent(in) :: r
        call define_all()
        concat_t = 10 * l%n + r
        call reset()
    end function
end module

program parenthesized_operand_02
    use parenthesized_operand_02_mod
    implicit none

    if ((x) + (x) /= 55) error stop 1
    if (-(x) /= -5) error stop 2
    if (.not. (x) == 5) error stop 3
    if (((x) .and. (x)) /= 10) error stop 4
    if ((x) // (i) /= 51) error stop 5
    print *, "ok"
end program
