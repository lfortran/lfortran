! An assumed-length character dummy of a bind(c) procedure that is an
! explicit-shape or assumed-size array corresponds to a C descriptor of the
! dummy's rank, whose elem_len is the length (F2023 18.3.7).
module bindc_char_assumed_len_03_m
    use iso_c_binding, only: c_char, c_int
    implicit none
    interface
        integer(c_int) function c_two(s) bind(c, name="bcal03_c_two")
            import :: c_char, c_int
            character(kind=c_char, len=*) :: s(2)
        end function
        integer(c_int) function c_n(s, n) bind(c, name="bcal03_c_n")
            import :: c_char, c_int
            integer(c_int), value :: n
            character(kind=c_char, len=*) :: s(n)
        end function
        integer(c_int) function c_size(s) bind(c, name="bcal03_c_size")
            import :: c_char, c_int
            character(kind=c_char, len=*) :: s(*)
        end function
        integer(c_int) function c_size2(s) bind(c, name="bcal03_c_size2")
            import :: c_char, c_int
            character(kind=c_char, len=*) :: s(2, *)
        end function
        integer(c_int) function c_default(s) bind(c, name="bcal03_c_default")
            import :: c_int
            character(len=*) :: s(2)
        end function
        integer(c_int) function c_drive() bind(c, name="bcal03_c_drive")
            import :: c_int
        end function
    end interface
contains
    subroutine f_two(s) bind(c, name="bcal03_f_two")
        character(kind=c_char, len=*) :: s(2)
        if (len(s) /= 4) error stop 20
        if (size(s) /= 2) error stop 21
        if (s(1) /= "abcd" .or. s(2) /= "efgh") error stop 22
        s(2) = "WXYZ"
    end subroutine

    subroutine f_size(s) bind(c, name="bcal03_f_size")
        character(kind=c_char, len=*) :: s(*)
        if (len(s) /= 2) error stop 30
        if (s(1) /= "ab" .or. s(3) /= "ef") error stop 31
        if (plain_size(s) /= 2) error stop 32
        if (c_size(s) /= 0) error stop 33
    end subroutine

    subroutine f_n(s, n) bind(c, name="bcal03_f_n")
        integer(c_int), value :: n
        character(kind=c_char, len=*) :: s(n)
        if (len(s) /= 3) error stop 40
        if (size(s) /= n) error stop 41
        if (s(n) /= "ghi") error stop 42
    end subroutine

    subroutine f_default(s) bind(c, name="bcal03_f_default")
        character(len=*) :: s(2)
        if (len(s) /= 5) error stop 50
        if (s(1) /= "hello" .or. s(2) /= "there") error stop 51
    end subroutine

    ! A non-bind(c) procedure, which takes the length as a hidden argument.
    integer function plain_size(s)
        character(len=*) :: s(*)
        plain_size = len(s)
    end function
end module

program bindc_char_assumed_len_03
    use bindc_char_assumed_len_03_m
    implicit none
    character(kind=c_char, len=4) :: x(2), z(3)
    character(kind=c_char, len=3) :: x3(3)
    character(kind=c_char, len=2) :: x2(3)
    character(kind=c_char, len=1) :: y(2, 2)
    character(len=5) :: d(2)

    ! Fortran calls C
    x = ["abcd", "efgh"]
    if (c_two(x) /= 0) error stop 1
    if (x(2) /= "Efgh") error stop 2
    z = ["....", "abcd", "efgh"]
    if (c_two(z(2:3)) /= 0) error stop 3
    if (z(3) /= "Efgh") error stop 4
    x3 = ["abc", "def", "ghi"]
    if (c_n(x3, 3) /= 0) error stop 5
    x2 = ["ab", "cd", "ef"]
    if (c_size(x2) /= 0) error stop 6
    y = reshape(["w", "x", "y", "z"], [2, 2])
    if (c_size2(y) /= 0) error stop 7
    d = ["hello", "there"]
    if (c_default(d) /= 0) error stop 8

    ! C calls Fortran
    if (c_drive() /= 0) error stop 9

    ! Fortran calls Fortran
    x = ["abcd", "efgh"]
    call f_two(x)
    if (x(1) /= "abcd" .or. x(2) /= "WXYZ") error stop 10
    z = ["....", "abcd", "efgh"]
    call f_two(z(2:3))
    if (z(3) /= "WXYZ") error stop 11
    call f_size(x2)
    call f_n(x3, 3)
    call f_n(x3(2:3), 2)
    call f_default(d)
    call f_default(["hello", "there"])
    print *, "ok"
end program
