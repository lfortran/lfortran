! The value of a function reference or an operation that returns a pointer, and of
! a conditional expression in parentheses, does not change with the target
module parenthesized_argument_09_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    interface operator(.p.)
        procedure :: pick, pick_array
    end interface
    interface operator(+)
        procedure :: plus, unary_plus
    end interface
    interface assignment(=)
        procedure :: assign_sum
    end interface
    integer, target :: s = 1, a(6) = [1, 2, 3, 4, 5, 6]
    character(3), target :: c(2) = ["abc", "def"]
    integer :: calls = 0
contains
    function get_s() result(p)
        integer, pointer :: p
        p => s
    end function
    function get_a() result(p)
        integer, pointer :: p(:)
        calls = calls + 1
        p => a
    end function
    function get_strided() result(p)
        integer, pointer :: p(:)
        p => a(1:5:2)
    end function
    function get_c() result(p)
        character(3), pointer :: p(:)
        p => c
    end function
    function pick(x, y) result(p)
        type(t), intent(in) :: x, y
        integer, pointer :: p
        p => s
    end function
    function pick_array(x, y) result(p)
        type(t), intent(in) :: x
        integer, intent(in) :: y
        integer, pointer :: p(:)
        p => a(:y)
    end function
    function plus(x, y) result(p)
        type(t), intent(in) :: x, y
        integer, pointer :: p
        p => s
    end function
    function unary_plus(x) result(p)
        type(t), intent(in) :: x
        integer, pointer :: p
        p => s
    end function
    subroutine assign_sum(x, y)
        type(t), intent(inout) :: x
        integer, intent(in) :: y(:)
        a = 99
        x%n = sum(y)
        a = [1, 2, 3, 4, 5, 6]
    end subroutine
    subroutine check(x, code)
        integer, intent(in) :: x, code
        s = 77
        if (x /= 1) error stop code
        s = 1
    end subroutine
    subroutine check_array(x, expected, code)
        integer, intent(in) :: x(:), expected(:), code
        a = 77
        if (size(x) /= size(expected)) error stop code
        if (any(x /= expected)) error stop code
        a = [1, 2, 3, 4, 5, 6]
    end subroutine
    subroutine check_characters(x)
        character(*), intent(in) :: x(:)
        c = "zzz"
        if (any(x /= ["abc", "def"])) error stop 30
        c = ["abc", "def"]
    end subroutine
    ! A result that is an array, and one that is a scalar
    function values(x) result(r)
        integer, intent(in) :: x
        integer :: r(2)
        s = 77
        r = x
        s = 1
    end function
    integer function value_of(x)
        integer, intent(in) :: x
        s = 77
        value_of = x
        s = 1
    end function
    subroutine define(x)
        integer, intent(inout) :: x
        x = 5
    end subroutine
    subroutine define_target(p)
        integer, pointer, intent(in) :: p
        p = 6
    end subroutine
end module

program parenthesized_argument_09
    use parenthesized_argument_09_mod
    implicit none
    type(t) :: x, y
    ! Functions: a reference is a variable, but not in parentheses
    call check((get_s()), 1)
    call check(+get_s(), 2)
    call check_array((get_a()), [1, 2, 3, 4, 5, 6], 3)
    if (calls /= 1) error stop 4
    call check_array(+get_a(), [1, 2, 3, 4, 5, 6], 5)
    call check_array((get_strided()), [1, 3, 5], 6)
    call check_characters((get_c()))
    call define(get_s())
    if (s /= 5) error stop 7
    s = 1
    if (any(values((get_s())) /= 1)) error stop 8
    if (value_of((get_s())) /= 1) error stop 9
    if (value_of(+get_s()) /= 1) error stop 15
    if (value_of((x + y)) /= 1) error stop 16
    ! Defined operations
    call check((x .p. y), 10)
    call check((x + y), 11)
    call check((+x), 12)
    call check_array((x .p. 4), [1, 2, 3, 4], 13)
    call define_target(x .p. y)
    if (s /= 6) error stop 14
    s = 1
    ! Defined assignment
    x = (get_a())
    if (x%n /= 21) error stop 20
    x = (get_strided())
    if (x%n /= 9) error stop 21
end program
