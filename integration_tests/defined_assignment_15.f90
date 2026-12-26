! The right side of a defined assignment `x = y` is passed as `(y)`: the
! procedure gets its value, also if it changes the variable `y` of its module.
! The parentheses are written here, because gfortran 16 passes `y` itself.
module defined_assignment_15_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    type :: u
        character(3) :: s(2) = "   "
    end type
    interface assignment(=)
        module procedure assign_integer, assign_array, assign_string, assign_logical, &
            assign_shape, assign_strings
    end interface
    integer :: i = 1, a(3) = [1, 2, 3]
    integer, target :: j = 1
    character(3) :: s = "abc"
    logical :: l = .true.
    real :: r(3) = [1, 2, 3]
    character(3) :: words(2) = ["abc", "def"]
contains
    subroutine assign_integer(x, y)
        type(t), intent(inout) :: x
        integer, intent(in) :: y
        i = -9
        j = -9
        x%n = y
        i = 1
        j = 1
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

    ! Dummy arguments of explicit shape
    subroutine assign_shape(x, y)
        type(t), intent(inout) :: x
        real, intent(in) :: y(3)
        r = -9
        x%n = int(sum(y))
        r = [1, 2, 3]
    end subroutine

    subroutine assign_strings(x, y)
        type(u), intent(inout) :: x
        character(3), intent(in) :: y(2)
        words = "---"
        x%s = y
        words = ["abc", "def"]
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
    type(u) :: z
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
    call assign_dummy(j)
    x = (r)
    if (x%n /= 6) error stop 7
    z = (words)
    if (any(z%s /= ["abc", "def"])) error stop 8
    call assign_dummy_array([1.0, 2.0, 3.0], ["ghi", "jkl"])
    print *, "ok"
contains
    ! The procedure may change `j` while `y` is associated with it, because both
    ! are targets
    subroutine assign_dummy(y)
        integer, target, intent(inout) :: y
        type(t) :: z
        z = (y)
        if (z%n /= 1) error stop 6
    end subroutine

    subroutine assign_dummy_array(y, s)
        real, intent(in) :: y(3)
        character(3), intent(in) :: s(2)
        type(t) :: z
        type(u) :: v
        z = y
        if (z%n /= 6) error stop 9
        v = s
        if (any(v%s /= ["ghi", "jkl"])) error stop 10
    end subroutine
end program
