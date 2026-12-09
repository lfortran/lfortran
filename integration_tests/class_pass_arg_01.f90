! Polymorphic (class(t)) type-bound subroutine and function calls with a
! non-first PASS(arg) dummy pass the receiver at pass_idx, including through
! class pointers, allocatables, dummy arguments, keyword arguments, and
! overridden bindings in extended types.
module class_pass_arg_01_m
    implicit none

    type :: Box
        integer :: n = 17
    contains
        procedure, pass(self) :: value => box_value
        procedure, pass(self) :: add => box_add
        procedure, pass(self) :: scaled_sum => box_scaled_sum
    end type Box

    type, extends(Box) :: ScaledBox
        integer :: factor = 2
    contains
        procedure, pass(self) :: value => scaled_value
        procedure, pass(self) :: add => scaled_add
    end type ScaledBox

contains

    integer function box_value(delta, self)
        integer, intent(in) :: delta
        class(Box), intent(in) :: self
        box_value = self%n + delta
    end function box_value

    subroutine box_add(k, self)
        integer, intent(in) :: k
        class(Box), intent(inout) :: self
        self%n = self%n + k
    end subroutine box_add

    integer function box_scaled_sum(a, b, self, extra)
        integer, intent(in) :: a, b
        class(Box), intent(in) :: self
        integer, intent(in), optional :: extra
        box_scaled_sum = self%n + a + 10 * b
        if (present(extra)) box_scaled_sum = box_scaled_sum + extra
    end function box_scaled_sum

    integer function scaled_value(delta, self)
        integer, intent(in) :: delta
        class(ScaledBox), intent(in) :: self
        scaled_value = self%factor * self%n + delta
    end function scaled_value

    subroutine scaled_add(k, self)
        integer, intent(in) :: k
        class(ScaledBox), intent(inout) :: self
        self%n = self%n + self%factor * k
    end subroutine scaled_add

    subroutine exercise_box(view)
        class(Box), intent(inout) :: view
        if (view%value(1) /= 18) error stop 1
        call view%add(k=3)
        if (view%value(delta=2) /= 22) error stop 2
        if (view%scaled_sum(4, 5) /= 74) error stop 3
        if (view%scaled_sum(b=2, a=3, extra=100) /= 143) error stop 4
    end subroutine exercise_box

    subroutine exercise_scaled(view)
        class(Box), intent(inout) :: view
        if (view%value(1) /= 35) error stop 5
        call view%add(3)
        if (view%value(delta=2) /= 48) error stop 6
    end subroutine exercise_scaled

end module class_pass_arg_01_m

program class_pass_arg_01
    use class_pass_arg_01_m
    implicit none
    type(Box), target :: obj
    type(ScaledBox), target :: sobj
    class(Box), pointer :: view
    class(Box), allocatable :: owner

    view => obj
    call exercise_box(view)
    if (obj%n /= 20) error stop 7
    if (view%value(5) /= 25) error stop 8

    allocate(Box :: owner)
    call exercise_box(owner)
    if (owner%value(2) /= 22) error stop 9
    deallocate(owner)

    view => sobj
    call exercise_scaled(view)
    if (sobj%n /= 23) error stop 10
    if (view%value(1) /= 47) error stop 11

    allocate(ScaledBox :: owner)
    call exercise_scaled(owner)
    if (owner%value(1) /= 47) error stop 12
    deallocate(owner)
    nullify(view)

    print *, "ok"
end program class_pass_arg_01
