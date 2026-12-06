! An assumed-length character dummy of a bind(c) procedure that is an
! explicit-shape or assumed-size array corresponds to a C descriptor of the
! dummy's rank, whose elem_len is the length (F2023 18.3.7).
module bindc_char_assumed_len_03_m
    use iso_c_binding, only: c_char, c_int
    implicit none
    integer :: ncalls = 0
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
        integer(c_int) function c_nref(n, s) bind(c, name="bcal03_c_nref")
            import :: c_char, c_int
            integer(c_int) :: n
            character(kind=c_char, len=*) :: s(n - 1)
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

    subroutine f_nref(n, s) bind(c, name="bcal03_f_nref")
        integer(c_int) :: n
        character(kind=c_char, len=*) :: s(n - 1)
        if (len(s) /= 3) error stop 60
        if (size(s) /= 2 .or. n /= 3) error stop 61
        if (s(1) /= "abc" .or. s(2) /= "def") error stop 62
    end subroutine

    ! Counts its references, so that a test can check that an actual
    ! argument is evaluated once.
    integer(c_int) function next(k)
        integer, intent(in) :: k
        ncalls = ncalls + 1
        next = k
    end function

    subroutine f_default(s) bind(c, name="bcal03_f_default")
        character(len=*) :: s(2)
        if (len(s) /= 5) error stop 50
        if (s(1) /= "hello" .or. s(2) /= "there") error stop 51
    end subroutine

    integer(c_int) function f_opt_two(s) bind(c, name="bcal03_f_opt_two")
        character(kind=c_char, len=*), optional :: s(2)
        f_opt_two = -1
        if (present(s)) f_opt_two = len(s)
    end function

    ! Forwards its optional dummy, absent or not, to a bind(c) procedure.
    integer function plain_opt_two(s)
        character(kind=c_char, len=*), optional :: s(2)
        plain_opt_two = f_opt_two(s)
    end function

    integer(c_int) function f_opt_size(s) bind(c, name="bcal03_f_opt_size")
        character(kind=c_char, len=*), optional :: s(*)
        f_opt_size = -1
        if (present(s)) f_opt_size = len(s)
    end function

    ! Forward an optional pointer or allocatable dummy to a bind(c)
    ! procedure whose dummy is neither.
    integer function ptr_opt_two(a)
        character(kind=c_char, len=:), pointer, optional :: a(:)
        ptr_opt_two = f_opt_two(a)
    end function

    integer function ptr_opt_size(a)
        character(kind=c_char, len=:), pointer, optional :: a(:)
        ptr_opt_size = f_opt_size(a)
    end function

    integer function alloc_opt_two(a)
        character(kind=c_char, len=:), allocatable, optional :: a(:)
        alloc_opt_two = f_opt_two(a)
    end function

    integer function alloc_opt_size(a)
        character(kind=c_char, len=:), allocatable, optional :: a(:)
        alloc_opt_size = f_opt_size(a)
    end function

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
    procedure(c_n), pointer :: pc
    character(kind=c_char, len=4), target :: t(3)
    character(kind=c_char, len=:), pointer :: pt(:)
    character(kind=c_char, len=:), allocatable :: at(:)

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

    ! An actual whose value an extent depends on is evaluated once
    ncalls = 0
    if (c_n(x3, next(3)) /= 0) error stop 12
    if (ncalls /= 1) error stop 13
    if (c_nref(next(3), x3(1:2)) /= 0) error stop 14
    if (ncalls /= 2) error stop 15
    call f_n(x3, next(3))
    if (ncalls /= 3) error stop 16
    call f_nref(next(3), x3(1:2))
    if (ncalls /= 4) error stop 17
    pc => c_n
    if (pc(x3, next(3)) /= 0) error stop 18
    if (ncalls /= 5) error stop 19

    ! An absent optional dummy forwarded from a procedure that is not
    ! bind(c) is absent
    if (f_opt_two() /= -1) error stop 23
    if (plain_opt_two() /= -1) error stop 24
    if (plain_opt_two(x) /= 4) error stop 25
    t = ["abcd", "efgh", "ijkl"]
    pt => t(2:3)
    if (ptr_opt_two(pt) /= 4) error stop 26
    if (ptr_opt_size(pt) /= 4) error stop 27
    pt => t(1:3:2)
    if (ptr_opt_size(pt) /= 4) error stop 28
    allocate(character(len=3) :: at(2))
    at = ["abc", "def"]
    if (alloc_opt_two(at) /= 3) error stop 29
    if (alloc_opt_size(at) /= 3) error stop 34
    ! An absent allocatable dummy is not checked here because of the false
    ! unallocated error of #19814
    if (ptr_opt_two() /= -1) error stop 35
    if (ptr_opt_size() /= -1) error stop 36
    print *, "ok"
end program
