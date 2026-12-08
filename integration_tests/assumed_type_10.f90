! A scalar type(*) dummy of a bind(c) procedure is the address of its
! actual argument (a C `void *`), both when the procedure is defined in C
! and when it is defined in Fortran.
module assumed_type_10_m
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_f_pointer, c_loc
    implicit none
    type, bind(c) :: pair
        integer(c_int) :: a, b
    end type
    interface
        subroutine csum(n, kind, buf, res) bind(c, name="at10_csum")
            import :: c_int
            integer(c_int), value :: n, kind
            type(*), intent(in) :: buf(*)
            type(*), intent(inout) :: res
        end subroutine
        subroutine set_int(res) bind(c, name="at10_set_int")
            type(*), intent(inout) :: res
        end subroutine
        subroutine set_chars(res) bind(c, name="at10_set_chars")
            type(*), intent(inout) :: res
        end subroutine
        subroutine set_pair(res) bind(c, name="at10_set_pair")
            type(*), intent(inout) :: res
        end subroutine
        function set_opt(res) bind(c, name="at10_set_opt") result(r)
            import :: c_int
            type(*), intent(inout), optional :: res
            integer(c_int) :: r
        end function
        function c_drive() bind(c, name="at10_c_drive") result(r)
            import :: c_int
            integer(c_int) :: r
        end function
    end interface
contains
    subroutine f_cloc(res) bind(c, name="at10_f_cloc")
        type(*), intent(inout), target :: res
        integer(c_int), pointer :: p
        call c_f_pointer(c_loc(res), p)
        p = 11
    end subroutine

    subroutine f_forward(res) bind(c, name="at10_f_forward")
        type(*), intent(inout) :: res
        call set_int(res)
    end subroutine

    function f_forward_opt(res) bind(c) result(r)
        type(*), intent(inout), optional :: res
        integer(c_int) :: r
        r = set_opt(res)
    end function

    subroutine forward(res)
        type(*), intent(inout) :: res
        call set_int(res)
    end subroutine

    ! An optional type(*) dummy passed on, present or absent, by a
    ! procedure that is not bind(c)
    function nb_forward_opt(res) result(r)
        type(*), intent(inout), optional :: res
        integer(c_int) :: r
        r = set_opt(res)
    end function

    ! ... by a bind(c) procedure through one that is not bind(c)
    function b_nb_forward_opt(res) bind(c) result(r)
        type(*), intent(inout), optional :: res
        integer(c_int) :: r
        r = nb_forward_opt(res)
    end function

    ! ... by internal procedures of a bind(c) host and of a host that is
    ! not bind(c)
    function b_host_opt(res) bind(c) result(r)
        type(*), intent(inout), optional :: res
        integer(c_int) :: r
        r = inner()
    contains
        function inner() result(q)
            integer(c_int) :: q
            q = set_opt(res)
        end function
    end function

    function nb_host_opt(res) result(r)
        type(*), intent(inout), optional :: res
        integer(c_int) :: r
        r = inner()
    contains
        function inner() result(q)
            integer(c_int) :: q
            q = set_opt(res)
        end function
    end function
end module

program assumed_type_10
    use assumed_type_10_m
    implicit none
    integer(c_int) :: a(3) = [8, 9, 10]
    real(c_double) :: b(3) = [0.5d0, 0.25d0, 0.125d0]
    integer(c_int) :: i, arr(3)
    integer(c_int), allocatable :: ia
    real(c_double) :: d
    character(len=3) :: s
    type(pair) :: pr

    ! The C procedure writes through the scalar type(*) dummy
    i = 0
    call csum(3, 1, a, i)
    if (i /= 27) error stop 1
    d = 0
    call csum(3, 2, b, d)
    if (abs(d - 0.875d0) > 1d-12) error stop 2

    ! Called from internal procedures with assumed-size dummies
    call sum_int(3, a)
    call sum_dbl(3, b)

    s = "abc"
    call set_chars(s)
    if (s /= "xyz") error stop 3
    pr = pair(0, 0)
    call set_pair(pr)
    if (pr%a /= 7 .or. pr%b /= 8) error stop 4
    allocate(ia)
    ia = 0
    call set_int(ia)
    if (ia /= 42) error stop 5
    arr = 0
    call set_int(arr(2))
    if (any(arr /= [0, 42, 0])) error stop 6

    ! A type(*) dummy passed on to a bind(c) procedure
    i = 0
    call forward(i)
    if (i /= 42) error stop 7
    i = 0
    call f_forward(i)
    if (i /= 42) error stop 8

    ! A bind(c) procedure defined in Fortran
    i = 0
    call f_cloc(i)
    if (i /= 11) error stop 9
    if (c_drive() /= 11042) error stop 10

    ! Optional scalar type(*) dummies
    i = 0
    if (set_opt(i) /= 0) error stop 11
    if (i /= 5) error stop 12
    if (set_opt() /= 1) error stop 13
    i = 0
    if (f_forward_opt(i) /= 0) error stop 14
    if (i /= 5) error stop 15
    if (f_forward_opt() /= 1) error stop 16
    i = 0
    if (nb_forward_opt(i) /= 0) error stop 19
    if (i /= 5) error stop 20
    if (nb_forward_opt() /= 1) error stop 21
    i = 0
    if (b_nb_forward_opt(i) /= 0) error stop 22
    if (i /= 5) error stop 23
    if (b_nb_forward_opt() /= 1) error stop 24
    i = 0
    if (b_host_opt(i) /= 0) error stop 25
    if (i /= 5) error stop 26
    if (b_host_opt() /= 1) error stop 27
    i = 0
    if (nb_host_opt(i) /= 0) error stop 28
    if (i /= 5) error stop 29
    if (nb_host_opt() /= 1) error stop 30
    print *, "ok"

contains

    subroutine sum_int(n, x)
        integer(c_int), intent(in) :: n
        integer(c_int), intent(in) :: x(*)
        integer(c_int) :: s
        s = 0
        call csum(n, 1, x, s)
        if (s /= 27) error stop 17
    end subroutine

    subroutine sum_dbl(n, x)
        integer(c_int), intent(in) :: n
        real(c_double), intent(in) :: x(*)
        real(c_double) :: s
        s = 0
        call csum(n, 2, x, s)
        if (abs(s - 0.875d0) > 1d-12) error stop 18
    end subroutine
end program
