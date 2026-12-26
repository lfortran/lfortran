program c_ptr_pointer_dummy_01
    ! POINTER and ALLOCATABLE type(c_ptr) dummy arguments
    use, intrinsic :: iso_c_binding, only: c_ptr, c_funptr, c_int, &
        c_loc, c_funloc, c_f_pointer, c_f_procpointer, c_null_ptr
    implicit none

    type :: box
        type(c_ptr), pointer :: item => null()
    end type

    integer, target :: numbers(2) = [11, 22]
    type(c_ptr), target :: first, second
    type(c_ptr), pointer :: view
    type(c_ptr), allocatable :: owned, moved
    type(box) :: holder
    type(c_funptr), target :: code

    first = c_loc(numbers(1))
    second = c_loc(numbers(2))

    ! Pointer dummies: association, reads, writes, disassociation
    nullify(view)
    if (has_target(view)) error stop 1
    call point_to(view, first)
    if (.not. associated(view, first)) error stop 2
    if (.not. has_target(view)) error stop 3
    if (value_of(view) /= 11) error stop 4
    call store(view, second)
    if (value_of(first) /= 22) error stop 5
    call forward(view, second)
    if (.not. associated(view, second)) error stop 6
    call release(view)
    if (associated(view)) error stop 7
    call release()
    call make(view)
    if (value_of(view) /= 11) error stop 8
    deallocate(view)

    ! A pointer component as the actual argument and as the target
    call point_to(holder%item, second)
    if (.not. associated(holder%item, second)) error stop 9
    call take(holder, view)
    if (.not. associated(view, second)) error stop 10
    call release(holder%item)
    if (associated(holder%item)) error stop 11

    ! Allocatable dummies
    if (is_there(owned)) error stop 12
    call fill(owned, 2)
    if (.not. is_there(owned)) error stop 13
    if (value_of(owned) /= 22) error stop 14
    call fill(owned, 1)
    if (value_of(owned) /= 11) error stop 15
    call move_alloc(owned, moved)
    if (allocated(owned)) error stop 16
    if (value_of(moved) /= 11) error stop 17
    call drop(moved)
    if (allocated(moved)) error stop 18

    ! A target that is not a pointer is the target of a pointer dummy
    if (target_value(first) /= 22) error stop 21
    if (target_value(second) /= 22) error stop 22
    if (.not. same_target(first, first)) error stop 23
    if (same_target(first, second)) error stop 24
    code = c_funloc(answer)
    if (call_target(code) /= 42) error stop 25

contains

    integer function target_value(p)
        type(c_ptr), pointer, intent(in) :: p
        integer, pointer :: n
        call c_f_pointer(p, n)
        target_value = n
    end function

    logical function same_target(p, t)
        type(c_ptr), pointer, intent(in) :: p
        type(c_ptr), target, intent(in) :: t
        same_target = associated(p, t)
    end function

    integer function call_target(p)
        type(c_funptr), pointer, intent(in) :: p
        procedure(answer), pointer :: f
        call c_f_procpointer(p, f)
        call_target = f()
    end function

    integer(c_int) function answer() bind(c)
        answer = 42
    end function

    integer function value_of(p)
        type(c_ptr), intent(in) :: p
        integer, pointer :: n
        call c_f_pointer(p, n)
        value_of = n
    end function

    logical function has_target(p)
        type(c_ptr), pointer, intent(in) :: p
        has_target = associated(p)
    end function

    subroutine point_to(p, t)
        type(c_ptr), pointer, intent(out) :: p
        type(c_ptr), target, intent(in) :: t
        p => t
    end subroutine

    subroutine forward(p, t)
        type(c_ptr), pointer :: p
        type(c_ptr), target :: t
        call point_to(p, t)
    end subroutine

    subroutine store(p, v)
        type(c_ptr), pointer :: p
        type(c_ptr), intent(in) :: v
        p = v
    end subroutine

    subroutine release(p)
        type(c_ptr), pointer, optional :: p
        if (present(p)) nullify(p)
    end subroutine

    subroutine make(p)
        type(c_ptr), pointer :: p
        allocate(p)
        p = c_loc(numbers(1))
    end subroutine

    subroutine take(b, p)
        type(box), intent(in) :: b
        type(c_ptr), pointer :: p
        p => b%item
    end subroutine

    logical function is_there(a)
        type(c_ptr), allocatable, intent(in) :: a
        is_there = allocated(a)
    end function

    subroutine fill(a, i)
        type(c_ptr), allocatable, intent(out) :: a
        integer, intent(in) :: i
        if (allocated(a)) error stop 19
        allocate(a)
        a = c_null_ptr
        a = c_loc(numbers(i))
    end subroutine

    subroutine drop(a)
        type(c_ptr), allocatable, intent(inout) :: a
        if (value_of(a) /= 11) error stop 20
        deallocate(a)
    end subroutine

end program
