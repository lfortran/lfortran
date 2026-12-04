! present() of an optional dummy of a bind(c) procedure is true exactly
! when the argument pointer is not null, whatever the argument holds
module bindc_78_mod
    use iso_c_binding, only: c_int, c_double, c_ptr, c_null_ptr, c_loc, &
        c_associated
    implicit none
    type, bind(c) :: pt
        integer(c_int) :: x, y
    end type
contains
    integer(c_int) function opt_int(p) bind(c)
        integer(c_int), intent(in), optional :: p
        opt_int = 0
        if (present(p)) opt_int = 1
    end function

    integer(c_int) function opt_double(p) bind(c)
        real(c_double), intent(inout), optional :: p
        opt_double = -1
        if (present(p)) then
            opt_double = int(p)
            p = 7
        end if
    end function

    integer(c_int) function opt_explicit(a) bind(c)
        integer(c_int), intent(in), optional :: a(3)
        opt_explicit = -1
        if (present(a)) opt_explicit = a(2)
    end function

    integer(c_int) function opt_adjustable(a, n) bind(c)
        integer(c_int), value :: n
        integer(c_int), intent(in), optional :: a(n)
        opt_adjustable = -1
        if (present(a)) opt_adjustable = sum(a)
    end function

    integer(c_int) function opt_assumed_size(a) bind(c)
        integer(c_int), intent(in), optional :: a(*)
        opt_assumed_size = -1
        if (present(a)) opt_assumed_size = a(3)
    end function

    integer(c_int) function opt_assumed_shape(a) bind(c)
        integer(c_int), intent(in), optional :: a(:)
        opt_assumed_shape = -1
        if (present(a)) opt_assumed_shape = size(a)
    end function

    integer(c_int) function opt_struct(t) bind(c)
        type(pt), intent(in), optional :: t
        opt_struct = -1
        if (present(t)) opt_struct = t%y
    end function

    integer(c_int) function opt_cptr(p) bind(c)
        type(c_ptr), optional :: p
        opt_cptr = -1
        if (present(p)) opt_cptr = merge(1, 0, c_associated(p))
    end function

    ! present() of a host's dummy in an internal procedure
    integer(c_int) function opt_host(p) bind(c)
        integer(c_int), optional :: p
        opt_host = inner()
    contains
        integer function inner()
            inner = 0
            if (present(p)) inner = 1
        end function
    end function
end module

program bindc_78
    use bindc_78_mod
    implicit none
    integer(c_int), target :: z, x(3) = [4, 5, 6]
    real(c_double) :: d
    type(pt) :: s
    type(c_ptr) :: q

    z = 0
    if (opt_int(z) /= 1) error stop 1
    if (opt_int() /= 0) error stop 2

    d = 3
    if (opt_double(d) /= 3) error stop 3
    if (d /= 7) error stop 4
    if (opt_double() /= -1) error stop 5

    if (opt_explicit(x) /= 5) error stop 6
    if (opt_explicit() /= -1) error stop 7

    if (opt_adjustable(x, 3) /= 15) error stop 8
    if (opt_adjustable(n=3) /= -1) error stop 9

    if (opt_assumed_size(x) /= 6) error stop 10
    if (opt_assumed_size() /= -1) error stop 11

    if (opt_assumed_shape(x) /= 3) error stop 12
    if (opt_assumed_shape() /= -1) error stop 13

    s = pt(1, 9)
    if (opt_struct(s) /= 9) error stop 14
    if (opt_struct() /= -1) error stop 15

    q = c_null_ptr
    if (opt_cptr(q) /= 0) error stop 16
    q = c_loc(z)
    if (opt_cptr(q) /= 1) error stop 17
    if (opt_cptr() /= -1) error stop 18

    if (opt_host(z) /= 1) error stop 19
    if (opt_host() /= 0) error stop 20
    print *, "ok"
end program
