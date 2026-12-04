! A scalar assumed-length character dummy of a bind(c) procedure is passed
! as a rank-0 C descriptor whose elem_len is the length (F2018 18.3.6).
module bindc_char_assumed_len_02_m
    use iso_c_binding, only: c_char, c_int
    implicit none
    interface
        ! Returns 0 if `s` is a rank-0 character descriptor of the string
        ! with number `id`.
        integer(c_int) function c_check(s, id) bind(c, name="bcal02_c_check")
            import :: c_char, c_int
            character(kind=c_char, len=*), intent(in) :: s
            integer(c_int), value :: id
        end function
        ! Sets the characters of `s` to "ABC...".
        subroutine c_fill(s) bind(c, name="bcal02_c_fill")
            import :: c_char
            character(kind=c_char, len=*), intent(inout) :: s
        end subroutine
        ! Calls the bind(c) procedures below from C; returns 0 on success.
        integer(c_int) function c_drive() bind(c, name="bcal02_c_drive")
            import :: c_int
        end function
    end interface
contains
    integer(c_int) function f_len(s) bind(c, name="bcal02_f_len")
        character(kind=c_char, len=*), intent(inout) :: s
        f_len = len(s)
        if (s(1:1) == "a") s(1:1) = "X"
    end function

    integer(c_int) function f_len_default(s) bind(c, name="bcal02_f_len_default")
        character(len=*), intent(in) :: s
        f_len_default = len(s)
        if (s /= "abcd") f_len_default = -2
    end function

    integer(c_int) function f_opt(s) bind(c, name="bcal02_f_opt")
        character(kind=c_char, len=*), intent(in), optional :: s
        if (present(s)) then
            f_opt = len(s)
        else
            f_opt = -1
        end if
    end function

    integer(c_int) function f_opt_forward(s) bind(c, name="bcal02_f_opt_forward")
        character(kind=c_char, len=*), intent(in), optional :: s
        f_opt_forward = f_opt(s)
    end function

    ! Forwards its optional dummy, absent or not, to a bind(c) procedure.
    integer(c_int) function plain_opt_forward(s)
        character(kind=c_char, len=*), intent(in), optional :: s
        plain_opt_forward = f_opt(s)
    end function

    subroutine f_out(s) bind(c, name="bcal02_f_out")
        character(kind=c_char, len=*), intent(out) :: s
        s = "xyz"
    end subroutine

    integer function plain_len(s)
        character(kind=c_char, len=*), intent(in) :: s
        plain_len = len(s)
    end function

    ! The dummy forwarded to non-bind(c), bind(c) Fortran and C procedures.
    subroutine f_forward(s, n) bind(c, name="bcal02_f_forward")
        character(kind=c_char, len=*), intent(in) :: s
        integer(c_int), value :: n
        if (len(s) /= n) error stop 20
        if (plain_len(s) /= n) error stop 21
        if (f_opt(s) /= n) error stop 22
        if (f_opt_forward(s) /= n) error stop 23
        if (len("[" // s // "]") /= n + 2) error stop 24
        if (s(n:n) /= "p") error stop 25
        if (c_check(s, 1) /= 0) error stop 26
    end subroutine
end module

program bindc_char_assumed_len_02
    use bindc_char_assumed_len_02_m
    implicit none
    character(kind=c_char, len=16) :: x = "abcdefghijklmnop"
    character(kind=c_char, len=6) :: y = "abc"
    character(kind=c_char, len=4) :: buf
    character(kind=c_char, len=5) :: w
    character(kind=c_char, len=:), pointer :: p
    character(kind=c_char, len=:), allocatable :: a

    ! Fortran -> C
    if (c_check(x, 1) /= 0) error stop 1
    if (c_check("text/html", 2) /= 0) error stop 2
    if (c_check(trim(y) // "!", 3) /= 0) error stop 3
    if (c_check(x(3:5), 4) /= 0) error stop 4
    buf = "...."
    call c_fill(buf)
    if (buf /= "ABCD") error stop 5

    ! C -> Fortran
    if (c_drive() /= 0) error stop 6

    ! Fortran -> Fortran
    buf = "abcd"
    if (f_len(buf) /= 4) error stop 7
    if (buf /= "Xbcd") error stop 8
    if (f_len_default("abcd") /= 4) error stop 9
    if (f_opt() /= -1) error stop 10
    if (f_opt("hello") /= 5) error stop 11
    if (f_opt_forward() /= -1) error stop 12
    if (f_opt_forward(x) /= 16) error stop 13
    w = "?????"
    call f_out(w)
    if (w /= "xyz") error stop 14
    call f_forward(x, 16)
    ! An absent optional dummy forwarded from a procedure that is not
    ! bind(c), and a disassociated pointer actual of a non-pointer optional
    ! dummy, are absent (F2018 15.5.2.12).
    if (plain_opt_forward() /= -1) error stop 15
    if (plain_opt_forward("hi") /= 2) error stop 16
    p => null()
    if (f_opt(p) /= -1) error stop 17
    allocate(character(len=3) :: p)
    p = "abc"
    if (f_opt(p) /= 3) error stop 18
    deallocate(p)
    a = "abcd"
    if (f_opt(a) /= 4) error stop 19
    a = ""
    if (f_opt(a) /= 0) error stop 30
    print *, "ok"
end program
