program c_string_assign_01
    implicit none

    type :: box_t
        character(4) :: tag
    end type

    character(5) :: s1
    character(3) :: s2
    character(:), allocatable :: a
    character(5), allocatable :: b
    type(box_t) :: box

    ! Fixed-length assignment: padding
    s1 = "abc"
    if (len(s1) /= 5) error stop 1
    if (s1 /= "abc  ") error stop 2

    ! Fixed-length assignment: truncation
    s2 = "abcdef"
    if (len(s2) /= 3) error stop 3
    if (s2 /= "abc") error stop 4

    ! Variable-to-variable assignment and reassignment
    s1 = s2
    if (s1 /= "abc  ") error stop 5
    s1 = "hello"
    if (s1 /= "hello") error stop 6
    s1 = "x"
    if (s1 /= "x    ") error stop 7

    ! Self-assignment
    s1 = s1
    if (s1 /= "x    ") error stop 8

    ! Derived-type character component
    box%tag = "ab"
    if (box%tag /= "ab  ") error stop 9
    box%tag = "123456"
    if (box%tag /= "1234") error stop 10

    ! Runtime-length and assumed-length procedures
    call check_runtime_len(4)
    call set_assumed(s1)
    if (s1 /= "hi   ") error stop 11

    ! Allocatable deferred-length character
    a = "hello"
    if (len(a) /= 5) error stop 12
    if (a /= "hello") error stop 13
    a = s2
    s2 = "zzz"
    if (a /= "abc") error stop 14
    a = "longer string"
    if (len(a) /= 13) error stop 15
    if (a /= "longer string") error stop 16
    a = a
    if (a /= "longer string") error stop 17

    ! Allocatable deferred-length intent(out) called twice
    call set_alloc(a, "first")
    if (a /= "first") error stop 18
    call set_alloc(a, "second")
    if (a /= "second") error stop 19

    ! Allocatable fixed-length character
    b = "ab"
    if (len(b) /= 5) error stop 20
    if (b /= "ab   ") error stop 21

    print *, "ok"
contains

    subroutine check_runtime_len(n)
        integer, intent(in) :: n
        character(n) :: y
        y = "ab"
        if (len(y) /= 4) error stop 22
        if (y /= "ab  ") error stop 23
        y = "123456"
        if (y /= "1234") error stop 24
    end subroutine

    subroutine set_assumed(x)
        character(*), intent(out) :: x
        x = "hi"
    end subroutine

    subroutine set_alloc(x, val)
        character(:), allocatable, intent(out) :: x
        character(*), intent(in) :: val
        x = val
    end subroutine

end program
