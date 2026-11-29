! A unary operator and defined operators bound to a parent type are applied
! to a polymorphic class(base_t) object whose dynamic type overrides the
! specific bindings. Each operator calls the binding of the dynamic type.

module operator_overloading_override_02_mod
    implicit none

    type :: base_t
        integer :: i = 0
    contains
        procedure :: neg
        procedure :: add
        generic :: operator(-) => neg
        generic :: operator(.neg.) => neg
        generic :: operator(.plus.) => add
    end type

    type, extends(base_t) :: child_t
    contains
        procedure :: neg => neg_child
        procedure :: add => add_child
    end type

contains

    elemental integer function neg(a)
        class(base_t), intent(in) :: a
        neg = -a%i
    end function

    elemental integer function neg_child(a)
        class(child_t), intent(in) :: a
        neg_child = -a%i - 100
    end function

    integer function add(a, b)
        class(base_t), intent(in) :: a
        integer, intent(in) :: b
        add = a%i + b
    end function

    integer function add_child(a, b)
        class(child_t), intent(in) :: a
        integer, intent(in) :: b
        add_child = a%i + b + 100
    end function

end module

program operator_overloading_override_02
    use operator_overloading_override_02_mod
    implicit none
    class(base_t), allocatable :: x, y
    class(base_t), allocatable :: xs(:)
    integer :: r(2)

    allocate(x, source=child_t(1))
    if (-x /= -101) error stop 1
    if (.neg. x /= -101) error stop 2
    if ((x .plus. 5) /= 106) error stop 3

    ! A dynamic type of base_t still calls the parent's bindings
    allocate(y, source=base_t(1))
    if (-y /= -1) error stop 4
    if (.neg. y /= -1) error stop 5
    if ((y .plus. 5) /= 6) error stop 6

    allocate(xs(2), source=child_t(2))
    r = -xs
    if (any(r /= -102)) error stop 7
    print *, "ok"
end program
