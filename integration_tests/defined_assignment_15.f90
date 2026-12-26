! The right side of a defined assignment `x = y` is passed as `(y)`: the
! procedure gets its value, also if it changes the variable `y` of its module.
! The parentheses are written here, because gfortran 16 passes `y` itself.
module defined_assignment_15_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    interface assignment(=)
        module procedure assign_integer, assign_array, assign_string, assign_logical
    end interface
    integer :: i = 1, a(3) = [1, 2, 3]
    character(3) :: s = "abc"
    logical :: l = .true.
contains
    subroutine assign_integer(x, y)
        type(t), intent(inout) :: x
        integer, intent(in) :: y
        i = -9
        x%n = y
        i = 1
    end subroutine

    subroutine assign_array(x, y)
        type(t), intent(inout) :: x
        integer, intent(in) :: y(:)
        a = -9
        x%n = sum(y)
        a = [1, 2, 3]
    end subroutine

    subroutine assign_string(x, y)
        type(t), intent(inout) :: x
        character(*), intent(in) :: y
        s = "---"
        x%n = index("xabc", y)
        s = "abc"
    end subroutine

    pure subroutine assign_logical(x, y)
        type(t), intent(inout) :: x
        logical, intent(in) :: y
        x%n = merge(1, 0, y)
    end subroutine
end module

program defined_assignment_15
    use defined_assignment_15_mod
    implicit none
    type(t) :: x
    integer :: local = 5
    x = (i)
    if (x%n /= 1) error stop 1
    x = (a)
    if (x%n /= 6) error stop 2
    x = (a(2:3))
    if (x%n /= 5) error stop 3
    x = (l)
    if (x%n /= 1) error stop 4
    x = local
    if (x%n /= 5) error stop 5
    call assign_dummy(i)
    print *, "ok"
contains
    subroutine assign_dummy(y)
        integer, intent(in) :: y
        type(t) :: z
        z = (y)
        if (z%n /= 1) error stop 6
    end subroutine
end program
