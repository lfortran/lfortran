! The right side of a defined assignment `x = y` is passed as `(y)`: the
! procedure gets its value, also if it changes `y` itself, a variable of its
! module or of its host.
module defined_assignment_16_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    interface assignment(=)
        module procedure assign_integer, assign_array, assign_string, assign_logical
    end interface
    type :: u
        integer :: n = 5
    contains
        procedure, pass(y) :: to_integer
        generic :: assignment(=) => to_integer
    end type
    class(u), allocatable :: w
    integer :: i = 1, a(3) = [1, 2, 3]
    integer, target :: j = 1
    character(3) :: s = "abc"
    logical :: l = .true.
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

    subroutine to_integer(x, y)
        integer, intent(inout) :: x
        class(u), intent(in) :: y
        w%n = -9
        x = y%n
        w%n = 5
    end subroutine

    ! The selector is assigned with the rank that it has in the block
    subroutine assign_selector(x, y)
        type(t), intent(inout) :: x
        integer, intent(in) :: y(..)
        select rank (y)
        rank (1)
            x = y
        end select
    end subroutine

    pure subroutine assign_logical(x, y)
        type(t), intent(inout) :: x
        logical, intent(in) :: y
        x%n = merge(1, 0, y)
    end subroutine
end module

program defined_assignment_16
    use defined_assignment_16_mod
    implicit none
    interface assignment(=)
        procedure assign_host
    end interface
    type(t) :: x
    real :: host = 3
    integer :: k
    x = i
    if (x%n /= 1) error stop 1
    x = a
    if (x%n /= 6) error stop 2
    x = a(1:3:2)
    if (x%n /= 4) error stop 3
    x = s
    if (x%n /= 2) error stop 4
    x = (s)
    if (x%n /= 2) error stop 5
    x = s(2:3)
    if (x%n /= 3) error stop 6
    x = host
    if (x%n /= 3) error stop 7
    call assign_dummy(j)
    allocate(w)
    k = w
    if (k /= 5) error stop 9
    k = (w)
    if (k /= 5) error stop 10
    call assign_selector(x, [1, 2, 3])
    if (x%n /= 6) error stop 11
    print *, "ok"
contains
    subroutine assign_host(x, y)
        type(t), intent(inout) :: x
        real, intent(in) :: y
        host = -9
        x%n = int(y)
    end subroutine

    ! The procedure may change `j` while `y` is associated with it, because both
    ! are targets
    subroutine assign_dummy(y)
        integer, target, intent(inout) :: y
        type(t) :: z
        z = y
        if (z%n /= 1) error stop 8
    end subroutine
end program
