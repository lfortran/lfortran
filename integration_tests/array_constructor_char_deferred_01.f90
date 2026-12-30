module array_constructor_char_deferred_01_mod
    implicit none

    type :: box_t
        character(len=:), allocatable :: items(:)
    end type
contains
    function f() result(r)
        character(len=:), allocatable :: r(:)
        r = ["ab", "cd"]
    end function

    function g() result(r)
        character(len=:), allocatable :: r(:)
        r = ["ef", "gh", "ij"]
    end function

    function f_len3() result(r)
        character(len=:), allocatable :: r(:)
        r = ["xyz", "uvw"]
    end function

    function f_empty() result(r)
        character(len=:), allocatable :: r(:)
        allocate(character(len=2) :: r(0))
    end function

    subroutine check_arr(x, exp_size, exp_len)
        character(len=*), intent(in) :: x(:)
        integer, intent(in) :: exp_size, exp_len
        if (size(x) /= exp_size) error stop 101
        if (len(x) /= exp_len) error stop 102
    end subroutine

    subroutine test_assumed(s)
        character(len=*), intent(in) :: s(:)
        character(len=:), allocatable :: b(:)
        b = [s]
        if (size(b) /= size(s) .or. len(b) /= len(s)) error stop 103
        if (b(1) /= s(1) .or. b(2) /= s(2)) error stop 104
    end subroutine
end module

program array_constructor_char_deferred_01
    use array_constructor_char_deferred_01_mod
    implicit none
    character(len=:), allocatable :: a(:)
    type(box_t) :: box
    integer :: n

    ! Unallocated target assigned array constructor containing deferred-length function call
    a = [f()]
    if (size(a) /= 2 .or. len(a) /= 2) error stop 1
    if (a(1) /= "ab" .or. a(2) /= "cd") error stop 2

    ! Deferred-length function call combined with string literal
    a = [f(), "ef"]
    if (size(a) /= 3 .or. len(a) /= 2) error stop 3
    if (a(1) /= "ab" .or. a(2) /= "cd" .or. a(3) /= "ef") error stop 4

    ! String literal first, then deferred-length function call
    a = ["00", f()]
    if (size(a) /= 3 .or. len(a) /= 2) error stop 5
    if (a(1) /= "00" .or. a(2) /= "ab" .or. a(3) /= "cd") error stop 6

    ! Two deferred-length function calls
    a = [f(), g()]
    if (size(a) /= 5 .or. len(a) /= 2) error stop 7
    if (a(1) /= "ab" .or. a(3) /= "ef" .or. a(5) /= "ij") error stop 8

    ! Reassignment when already allocated with different length and same size
    a = ["1234", "5678"]
    a = [f()]
    if (size(a) /= 2 .or. len(a) /= 2) error stop 9
    if (a(1) /= "ab" .or. a(2) /= "cd") error stop 10

    ! Reassignment with different length and different size
    a = ["p"]
    a = [f_len3()]
    if (size(a) /= 2 .or. len(a) /= 3) error stop 11
    if (a(1) /= "xyz" .or. a(2) /= "uvw") error stop 12

    ! Self-referencing reallocation
    a = [a, "rst"]
    if (size(a) /= 3 .or. len(a) /= 3) error stop 13
    if (a(1) /= "xyz" .or. a(2) /= "uvw" .or. a(3) /= "rst") error stop 14

    ! Empty deferred-length function result
    a = [f_empty()]
    if (size(a) /= 0 .or. len(a) /= 2) error stop 15

    ! Empty result combined with literal
    a = [f_empty(), "zz"]
    if (size(a) /= 1 .or. len(a) /= 2) error stop 16
    if (a(1) /= "zz") error stop 17

    ! Nested array constructor
    a = [[f()]]
    if (size(a) /= 2 .or. len(a) /= 2) error stop 18
    if (a(1) /= "ab" .or. a(2) /= "cd") error stop 19

    ! Derived-type allocatable deferred-length component target
    box%items = [f(), "ef"]
    if (size(box%items) /= 3 .or. len(box%items) /= 2) error stop 20
    if (box%items(1) /= "ab" .or. box%items(3) /= "ef") error stop 21

    ! Runtime type-spec length with empty constructor and function call
    n = 4
    a = [character(len=n) :: ]
    if (size(a) /= 0 .or. len(a) /= 4) error stop 22

    a = [character(len=n) :: f()]
    if (size(a) /= 2 .or. len(a) /= 4) error stop 23
    if (a(1) /= "ab  " .or. a(2) /= "cd  ") error stop 24

    ! Non-target usage (temporary allocation for actual argument)
    call check_arr([f()], 2, 2)
    call check_arr([f(), "ef"], 3, 2)

    ! Assumed-length dummy argument in array constructor
    call test_assumed(["hello", "world"])

    print *, "ok"
end program
