program derived_types_char_array_print_01
    implicit none

    type t_basic
        character(3) :: s
        integer :: arr(2)
    end type

    type t_multi
        character(3) :: s1
        integer :: iarr(2)
        character(4) :: s2
        real :: rarr(2)
    end type

    type t_inner
        character(3) :: s
    end type

    type t_nested
        type(t_inner) :: inner
        integer :: arr(2)
    end type

    type t_padded
        integer(1) :: tag
        character(3) :: s
        integer(8) :: arr(2)
    end type

    type(t_basic) :: a, arr_t(2)
    type(t_multi) :: m
    type(t_nested) :: n
    type(t_padded) :: p
    character(3) :: sarr(3)
    character(128) :: buf
    character(10) :: s_out, s_out2
    integer :: i1, i2, i3, i4
    integer(1) :: tag_out
    integer(8) :: j1, j2
    real :: r1, r2

    ! 1. Basic derived type: fixed-length character followed by integer array
    a%s = "abc"
    a%arr = [10, 20]
    print *, a
    write(buf, *) a
    read(buf, *) s_out, i1, i2
    if (trim(s_out) /= "abc" .or. i1 /= 10 .or. i2 /= 20) error stop 1

    ! 2. Formatted write of the same derived type
    write(buf, '(a, 2i4)') a
    if (trim(buf) /= "abc  10  20") error stop 2

    ! 3. Multiple character and array components
    m%s1 = "xyz"
    m%iarr = [100, 200]
    m%s2 = "pqrs"
    m%rarr = [1.5, 2.5]
    write(buf, *) m
    read(buf, *) s_out, i1, i2, s_out2, r1, r2
    if (trim(s_out) /= "xyz" .or. i1 /= 100 .or. i2 /= 200) error stop 3
    if (trim(s_out2) /= "pqrs" .or. abs(r1 - 1.5) > 1.0e-5 .or. abs(r2 - 2.5) > 1.0e-5) error stop 4

    ! 4. Array of derived types with character + array components
    arr_t(1)%s = "one"
    arr_t(1)%arr = [1, 2]
    arr_t(2)%s = "two"
    arr_t(2)%arr = [3, 4]
    write(buf, *) arr_t
    read(buf, *) s_out, i1, i2, s_out2, i3, i4
    if (trim(s_out) /= "one" .or. i1 /= 1 .or. i2 /= 2) error stop 5
    if (trim(s_out2) /= "two" .or. i3 /= 3 .or. i4 /= 4) error stop 6

    ! 5. Nested derived type with character component followed by array
    n%inner%s = "hij"
    n%arr = [30, 40]
    write(buf, *) n
    read(buf, *) s_out, i1, i2
    if (trim(s_out) /= "hij" .or. i1 /= 30 .or. i2 /= 40) error stop 7

    ! 6. Derived type with alignment padding around character component
    p%tag = 7_1
    p%s = "pad"
    p%arr = [500_8, 600_8]
    write(buf, *) p
    read(buf, *) tag_out, s_out, j1, j2
    if (tag_out /= 7_1 .or. trim(s_out) /= "pad" .or. j1 /= 500_8 .or. j2 /= 600_8) error stop 8

    ! 7. Top-level character array still advances element-by-element
    sarr = ["foo", "bar", "baz"]
    write(buf, *) sarr
    if (trim(adjustl(buf)) /= "foobarbaz") error stop 9

    print *, "ok"
end program
