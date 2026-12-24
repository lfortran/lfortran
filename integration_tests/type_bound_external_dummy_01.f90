! A procedure passed to a dummy procedure without an explicit interface in a
! reference to a type-bound function: with the passed object in the first or in
! another place, NOPASS, through a generic binding, and in an extended type.
module type_bound_external_dummy_01_m
    implicit none

    type :: table
        real(8) :: nodes(3) = [1, 2, 4]
    contains
        procedure :: apply
        procedure, pass(self) :: apply_second
        procedure, nopass :: at_node
        procedure :: has_positive
        procedure, private :: apply_twice
        procedure, private, nopass :: at_value
        generic :: twice => apply_twice
        generic :: at => at_value
        procedure :: replaced => apply
    end type

    type, extends(table) :: scaled_table
    contains
        procedure :: replaced => apply_scaled
    end type

contains

    real(8) function apply(self, f)
        class(table), intent(in) :: self
        real(8), external :: f
        apply = f(self%nodes, 3)
    end function

    real(8) function apply_scaled(self, f)
        class(scaled_table), intent(in) :: self
        real(8), external :: f
        apply_scaled = 100*f(self%nodes, 3)
    end function

    real(8) function apply_second(n, self, f)
        integer, intent(in) :: n
        class(table), intent(in) :: self
        real(8), external :: f
        apply_second = f(self%nodes, n)
    end function

    real(8) function at_node(f, node)
        real(8), external :: f
        real(8), intent(in) :: node
        real(8) :: a(1)
        a = node
        at_node = f(a, 1)
    end function

    logical function has_positive(self, f, n)
        class(table), intent(in) :: self
        real(8), external :: f
        integer, intent(in) :: n
        has_positive = f(self%nodes, n) > 0
    end function

    real(8) function apply_twice(self, f, g)
        class(table), intent(in) :: self
        real(8), external :: f, g
        apply_twice = f(self%nodes, 3) + g(self%nodes, 3)
    end function

    real(8) function at_value(f, x)
        real(8), external :: f
        real(8), intent(in) :: x(2)
        at_value = f(x, 2)
    end function

    real(8) function total(a, n)
        integer, intent(in) :: n
        real(8), intent(in) :: a(n)
        total = sum(a)
    end function

    real(8) function lowered(a, n)
        integer, intent(in) :: n
        real(8), intent(in) :: a(n)
        lowered = sum(a) - 10
    end function

    ! The actual argument is itself a dummy procedure
    real(8) function forward(t, h)
        class(table), intent(in) :: t
        real(8), external :: h
        forward = t%apply(h)
    end function

end module

program type_bound_external_dummy_01
    use type_bound_external_dummy_01_m
    implicit none
    type(table) :: t
    class(table), allocatable :: c

    if (t%apply(total) /= 7) error stop 1
    if (t%apply(f=lowered) /= -3) error stop 2
    if (t%apply_second(2, total) /= 3) error stop 3
    if (t%apply_second(n=1, f=lowered) /= -9) error stop 4
    if (t%at_node(total, 5d0) /= 5) error stop 5
    if (.not. t%has_positive(total, 1)) error stop 6
    if (t%has_positive(lowered, 3)) error stop 7
    if (t%twice(total, lowered) /= 4) error stop 8
    if (t%at(lowered, [6d0, 7d0]) /= 3) error stop 9
    if (forward(t, total) /= 7) error stop 10

    allocate(scaled_table :: c)
    if (c%apply(total) /= 7) error stop 11
    if (c%replaced(total) /= 700) error stop 12
    if (c%twice(lowered, lowered) /= -6) error stop 13
    print *, "ok"
end program
