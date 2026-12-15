! Defined assignment(=) propagates through nested derived-type components
! and fixed-size arrays of derived types, and inherited deferred assignment(=)
! overrides resolve to the concrete binding.
module defined_assignment_override_02_m
    implicit none
    integer :: item_calls = 0, child_calls = 0

    type :: Item
        integer :: n = 10
    contains
        procedure :: assign_item
        generic :: assignment(=) => assign_item
    end type

    type :: InnerBox
        type(Item) :: inner_item
    end type

    type :: Envelope
        type(Item) :: direct
        type(InnerBox) :: box
    end type

    type, abstract :: Base
    contains
        procedure(assign_sig), deferred :: assign
        generic :: assignment(=) => assign
    end type

    type, extends(Base) :: Child
        integer :: n = 10
    contains
        procedure :: assign => assign_child
    end type

    abstract interface
        subroutine assign_sig(self, other)
            import Base, Child
            class(Base), intent(inout) :: self
            type(Child), intent(in) :: other
        end subroutine
    end interface

contains

    subroutine assign_item(self, other)
        class(Item), intent(inout) :: self
        class(Item), intent(in) :: other
        self%n = self%n + other%n
        item_calls = item_calls + 1
    end subroutine

    subroutine assign_child(self, other)
        class(Child), intent(inout) :: self
        type(Child), intent(in) :: other
        self%n = self%n + other%n
        child_calls = child_calls + 1
    end subroutine

end module

program defined_assignment_override_02
    use defined_assignment_override_02_m
    implicit none
    type(Child) :: c_src, c_dst
    type(Envelope) :: src, dst

    ! Direct inherited deferred assignment(=) override
    c_src%n = 3
    c_dst = c_src
    if (child_calls /= 1 .or. c_dst%n /= 13) error stop 1

    ! Component propagation through nested structs
    src%direct%n = 3
    src%box%inner_item%n = 5

    dst = src
    if (dst%direct%n /= 13) error stop 2
    if (dst%box%inner_item%n /= 15) error stop 3
    if (item_calls /= 2) error stop 4
    print *, "ok"
end program
