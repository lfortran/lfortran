module rewind_04_mod
    implicit none

    interface operator(.pick.)
        module procedure pick_unit
    end interface

contains

    integer function pick_unit(cond, u)
        logical, intent(in) :: cond
        integer, intent(in) :: u
        if (cond) then
            pick_unit = u
        else
            pick_unit = -1
        end if
    end function

end module rewind_04_mod

program rewind_04
    ! Test short-form REWIND, BACKSPACE, ENDFILE / END FILE, and FLUSH
    ! without parentheses using structure components, array elements, and
    ! scalar integer expressions as the file-unit-number.
    use rewind_04_mod
    implicit none

    type :: inner_t
        integer :: iu
        integer :: units(2)
    end type

    type :: outer_t
        type(inner_t) :: inner
    end type

    type(inner_t) :: io
    type(outer_t) :: arr(2)
    integer :: units(2)
    integer :: a, b, c, x, ios
    character(len=1) :: s1, s2

    io%iu = 10
    io%units(2) = 10
    arr(2)%inner%iu = 10
    arr(2)%inner%units(1) = 10
    units(1) = 10
    a = 1
    b = 2
    c = 3
    s1 = "a"
    s2 = "b"

    open(io%iu, status="scratch")

    ! Write two records and test FLUSH and REWIND with structure components
    ! and general expressions
    write(io%iu, *) 42
    write(io%iu, *) 99

    flush io%iu
    flush arr(2)%inner%iu
    flush io%units(2)
    flush arr(2)%inner%units(1)
    flush units(1)
    flush io%iu + 0
    flush io%iu * 1 + (2 - 2)
    flush get_unit(io)
    flush(io%iu)
    flush(unit=io%iu, iostat=ios)
    if (ios /= 0) error stop 1

    rewind io%iu
    read(io%iu, *) x
    if (x /= 42) error stop 2

    ! Test BACKSPACE with structure components and expressions
    backspace io%iu
    read(io%iu, *) x
    if (x /= 42) error stop 3

    backspace arr(2)%inner%iu
    read(io%iu, *) x
    if (x /= 42) error stop 4

    backspace io%units(2)
    read(io%iu, *) x
    if (x /= 42) error stop 5

    backspace io%iu + 0
    read(io%iu, *) x
    if (x /= 42) error stop 6

    backspace get_unit(io)
    read(io%iu, *) x
    if (x /= 42) error stop 7

    backspace(io%iu)
    read(io%iu, *) x
    if (x /= 42) error stop 8

    backspace(unit=io%iu, iostat=ios)
    if (ios /= 0) error stop 9
    read(io%iu, *) x
    if (x /= 42) error stop 10

    ! Read second record, then test REWIND variants
    read(io%iu, *) x
    if (x /= 99) error stop 11

    rewind arr(2)%inner%iu
    read(io%iu, *) x
    if (x /= 42) error stop 12

    rewind io%units(2)
    read(io%iu, *) x
    if (x /= 42) error stop 13

    rewind arr(2)%inner%units(1)
    read(io%iu, *) x
    if (x /= 42) error stop 14

    rewind io%iu + 0
    read(io%iu, *) x
    if (x /= 42) error stop 15

    rewind io%iu * 1 + (2 - 2)
    read(io%iu, *) x
    if (x /= 42) error stop 16

    rewind get_unit(io)
    read(io%iu, *) x
    if (x /= 42) error stop 17

    rewind(io%iu)
    read(io%iu, *) x
    if (x /= 42) error stop 18

    rewind(unit=io%iu, iostat=ios)
    if (ios /= 0) error stop 19
    read(io%iu, *) x
    if (x /= 42) error stop 20

    ! Test operator precedence and associativity in file_unit_expr across
    ! arithmetic, concatenation, relational, logical, and defined operators
    flush a + b == c .pick. io%iu

    rewind io%iu - 3 - 2 + 5
    read(io%iu, *) x
    if (x /= 42) error stop 21

    rewind 2 * 3 + 4
    read(io%iu, *) x
    if (x /= 42) error stop 22

    rewind 2 ** 3 + 2
    read(io%iu, *) x
    if (x /= 42) error stop 23

    rewind a + b == c .pick. io%iu
    read(io%iu, *) x
    if (x /= 42) error stop 24

    rewind a + b == c .and. b < c .pick. io%iu
    read(io%iu, *) x
    if (x /= 42) error stop 25

    rewind a == b .or. a + b == c .pick. io%iu
    read(io%iu, *) x
    if (x /= 42) error stop 26

    rewind s1 // s2 == "ab" .pick. io%iu
    read(io%iu, *) x
    if (x /= 42) error stop 27

    backspace a + b == c .pick. io%iu
    read(io%iu, *) x
    if (x /= 42) error stop 28

    ! Test ENDFILE and END FILE with structure components, array elements,
    ! and expressions (truncate after first record)
    endfile io%iu
    rewind io%iu
    read(io%iu, *) x
    if (x /= 42) error stop 29
    read(io%iu, *, iostat=ios) x
    if (ios >= 0) error stop 30

    rewind io%iu
    write(io%iu, *) 77
    end file arr(2)%inner%iu
    rewind io%iu
    read(io%iu, *) x
    if (x /= 77) error stop 31
    read(io%iu, *, iostat=ios) x
    if (ios >= 0) error stop 32

    rewind io%iu
    write(io%iu, *) 88
    endfile units(1)
    rewind io%iu
    read(io%iu, *) x
    if (x /= 88) error stop 33
    read(io%iu, *, iostat=ios) x
    if (ios >= 0) error stop 34

    rewind io%iu
    write(io%iu, *) 91
    endfile io%iu + 0
    rewind io%iu
    read(io%iu, *) x
    if (x /= 91) error stop 35
    read(io%iu, *, iostat=ios) x
    if (ios >= 0) error stop 36

    rewind io%iu
    write(io%iu, *) 92
    endfile(unit=io%iu, iostat=ios)
    if (ios /= 0) error stop 37
    rewind io%iu
    read(io%iu, *) x
    if (x /= 92) error stop 38
    read(io%iu, *, iostat=ios) x
    if (ios >= 0) error stop 39

    rewind io%iu
    write(io%iu, *) 93
    endfile a + b == c .pick. io%iu
    rewind io%iu
    read(io%iu, *) x
    if (x /= 93) error stop 40
    read(io%iu, *, iostat=ios) x
    if (ios >= 0) error stop 41

    close(io%iu)
    print *, "PASS"

contains

    integer function get_unit(s)
        type(inner_t), intent(in) :: s
        get_unit = s%iu
    end function

end program rewind_04
