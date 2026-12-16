! Enclosing intrinsic assignment resolves inherited deferred assignment(=)
! overrides for concrete components, nested components, allocatable components,
! allocatable arrays, and polymorphic allocatable components via dynamic vtable
! dispatch (F2023 10.2.1.3).
module defined_assignment_override_03_m
    implicit none
    integer :: child_calls = 0, grandchild_calls = 0

    type, abstract :: Base
    contains
        procedure(assign_sig), deferred, pass(other) :: assign
        generic :: assignment(=) => assign
    end type

    abstract interface
        subroutine assign_sig(self, other)
            import Base
            class(Base), intent(inout) :: self
            class(Base), intent(in) :: other
        end subroutine
    end interface

    type, extends(Base) :: Child
        integer :: n = 10
    contains
        procedure, pass(other) :: assign => assign_child
    end type

    type, extends(Child) :: Grandchild
    contains
        procedure, pass(other) :: assign => assign_grandchild
    end type

    type :: InnerBox
        type(Grandchild) :: inner_gc
    end type

    type :: Envelope
        type(Grandchild) :: concrete
        type(Grandchild), allocatable :: alloc_gc
        class(Base), allocatable :: polymorphic
        type(InnerBox) :: box
        type(InnerBox), allocatable :: alloc_boxes(:)
    end type

contains

    subroutine assign_child(self, other)
        class(Base), intent(inout) :: self
        class(Child), intent(in) :: other
        select type(self)
        class is (Child)
            self%n = self%n + other%n
        end select
        child_calls = child_calls + 1
    end subroutine

    subroutine assign_grandchild(self, other)
        class(Base), intent(inout) :: self
        class(Grandchild), intent(in) :: other
        select type(self)
        class is (Child)
            self%n = self%n + other%n + 100
        end select
        grandchild_calls = grandchild_calls + 1
    end subroutine

end module

program defined_assignment_override_03
    use defined_assignment_override_03_m
    implicit none
    type(Envelope) :: src, dst

    src%concrete%n = 3
    allocate(src%alloc_gc)
    src%alloc_gc%n = 7
    allocate(dst%alloc_gc)
    dst%alloc_gc%n = 20
    allocate(Grandchild :: src%polymorphic)
    select type (p => src%polymorphic)
    type is (Grandchild)
        p%n = 4
    end select
    src%box%inner_gc%n = 6
    allocate(src%alloc_boxes(2))
    src%alloc_boxes(1)%inner_gc%n = 1
    src%alloc_boxes(2)%inner_gc%n = 2

    dst = src
    if (child_calls /= 0 .or. grandchild_calls /= 6) error stop 1
    if (dst%concrete%n /= 113) error stop 2
    if (dst%alloc_gc%n /= 117) error stop 3
    if (dst%box%inner_gc%n /= 116) error stop 4
    if (dst%alloc_boxes(1)%inner_gc%n /= 111) error stop 5
    if (dst%alloc_boxes(2)%inner_gc%n /= 112) error stop 6
    select type (p => dst%polymorphic)
    type is (Grandchild)
        if (p%n /= 114) error stop 7
    class default
        error stop 8
    end select

    ! Self-assignment preserves source values while re-allocating allocatable
    ! components with default initialization (F2018 10.2.1.3 p15, 20.6.5 (19))
    dst = dst
    if (child_calls /= 0 .or. grandchild_calls /= 12) error stop 9
    if (dst%concrete%n /= 326) error stop 10
    if (dst%alloc_gc%n /= 227) error stop 11
    if (dst%box%inner_gc%n /= 332) error stop 12
    if (dst%alloc_boxes(1)%inner_gc%n /= 221) error stop 13
    if (dst%alloc_boxes(2)%inner_gc%n /= 222) error stop 14
    select type (p => dst%polymorphic)
    type is (Grandchild)
        if (p%n /= 224) error stop 15
    class default
        error stop 16
    end select
    print *, "ok"
end program
