! `f((c ? x : y))` passes one of the variables, but `f(((c ? x : y)))` its value.
! A defined operation is not a variable, also if its function returns a pointer.
module parenthesized_argument_10_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    interface operator(.p.)
        procedure :: pick
    end interface
    interface operator(+)
        procedure :: unary_plus
    end interface
    interface assignment(=)
        procedure :: assign_sum
    end interface
    integer, target :: x = 1, y = 2, a(3) = [1, 2, 3], b(3) = [4, 5, 6]
    character(3) :: c = "abc", d = "def"
contains
    function pick(u, v) result(p)
        type(t), intent(in) :: u, v
        integer, pointer :: p
        p => x
    end function
    function unary_plus(u) result(p)
        type(t), intent(in) :: u
        integer, pointer :: p
        p => x
    end function
    function get_a() result(p)
        integer, pointer :: p(:)
        p => a
    end function
    subroutine assign_sum(u, v)
        type(t), intent(inout) :: u
        integer, intent(in) :: v(:)
        a = 99
        u%n = sum(v)
        a = [1, 2, 3]
    end subroutine
    subroutine check(u, expected, code)
        integer, intent(in) :: u, expected, code
        x = 77
        y = 88
        if (u /= expected) error stop code
        x = 1
        y = 2
    end subroutine
    subroutine check_array(u, expected, code)
        integer, intent(in) :: u(:), expected(:), code
        a = 77
        b = 88
        if (any(u /= expected)) error stop code
        a = [1, 2, 3]
        b = [4, 5, 6]
    end subroutine
    subroutine check_character(u, expected, code)
        character(*), intent(in) :: u, expected
        integer, intent(in) :: code
        c = "xxx"
        d = "yyy"
        if (u /= expected) error stop code
        c = "abc"
        d = "def"
    end subroutine
    integer function value_of(u)
        integer, intent(in) :: u
        x = 77
        value_of = u
        x = 1
    end function
    elemental integer function twice(i)
        integer, intent(in) :: i
        twice = 2*i
    end function
    function codes(u) result(r)
        character(*), intent(in) :: u
        integer :: r(len(u)), i
        r = [(iachar(u(i:i)), i = 1, len(u))]
    end function
    function repeated(u) result(r)
        character(*), intent(in) :: u
        character(2*len(u)) :: r
        c = "xxx"
        r = u // u
    end function
    integer function length(u)
        character(*), intent(in), optional :: u
        length = -1
        if (present(u)) length = len(u)
    end function
    subroutine define(u)
        integer, intent(inout) :: u
        u = 5
    end subroutine
end module

program parenthesized_argument_10
    use parenthesized_argument_10_mod
    implicit none
    type(t) :: u, v
    integer, pointer :: p
    logical :: first
    integer :: i
    do i = 1, 2
        first = i == 1
        call check(((first ? x : y)), i, 1)
        call check_array(((first ? a : b)), (first ? [1, 2, 3] : [4, 5, 6]), 2)
        call check_character(((first ? c : d)), (first ? "abc" : "def"), 3)
        call define((first ? x : y))
        if ((first ? x : y) /= 5) error stop 4
        x = 1
        y = 2
    end do
    call check(u .p. v, 1, 5)
    call check(+u, 1, 6)
    if (value_of(u .p. v) /= 1) error stop 8
    if (value_of(+u) /= 1) error stop 9
    u = get_a()
    if (u%n /= 6) error stop 7
    p => x
    x = 1
    first = .true.
    if (value_of(((first ? p : y))) /= 1) error stop 10
    if (value_of(((associated(p) ? p : p))) /= 1) error stop 11
    if (value_of(u=((.not. first ? p : (first ? x : y)))) /= 1) error stop 12
    if (any(twice(((first ? a : b))) /= [2, 4, 6])) error stop 13
    if (any(codes(((first ? c : d))) /= [97, 98, 99])) error stop 14
    if (repeated(((first ? c : d))) /= "abcabc") error stop 15
    c = "abc"
    if (length(((first ? c : d))) /= 3) error stop 16
    if (length((first ? .nil. : d)) /= -1) error stop 17
end program
