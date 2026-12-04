! An absent optional dummy of a bind(c) procedure that is passed on to an
! optional dummy of a procedure that is not bind(c) and takes it by value
! (VALUE, or an intent(in) type(c_ptr)) is not read by the call; a present
! one is read at every call, also in a DO WHILE condition
module bindc_81_mod
    use iso_c_binding, only: c_int, c_double, c_bool, c_double_complex, &
        c_ptr, c_null_ptr, c_associated, c_loc
    implicit none
    type, bind(c) :: pair
        integer(c_int) :: x, y
    end type
contains
    subroutine take_int(b, expect)
        integer(c_int), value, optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 1
        if (present(b)) then
            if (b /= 5) error stop 2
            b = 0
        end if
    end subroutine

    subroutine take_double(b, expect)
        real(c_double), value, optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 3
        if (present(b)) then
            if (b /= 2.5_c_double) error stop 4
        end if
    end subroutine

    subroutine take_bool(b, expect)
        logical(c_bool), value, optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 5
        if (present(b)) then
            if (.not. b) error stop 6
        end if
    end subroutine

    subroutine take_complex(b, expect)
        complex(c_double_complex), value, optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 7
        if (present(b)) then
            if (b /= (1.0_c_double, 2.0_c_double)) error stop 8
        end if
    end subroutine

    subroutine take_pair(b, expect)
        type(pair), value, optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 9
        if (present(b)) then
            if (b%x /= 3 .or. b%y /= 4) error stop 10
        end if
    end subroutine

    subroutine take_cptr_in(b, expect)
        type(c_ptr), optional, intent(in) :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 11
        if (present(b)) then
            if (c_associated(b)) error stop 12
        end if
    end subroutine

    subroutine take_cptr_value(b, expect)
        type(c_ptr), value, optional :: b
        logical, intent(in) :: expect
        if (present(b) .neqv. expect) error stop 13
        if (present(b)) then
            if (c_associated(b)) error stop 14
        end if
    end subroutine

    integer function int_or_minus_one(b) result(r)
        integer(c_int), value, optional :: b
        if (present(b)) then
            r = b
        else
            r = -1
        end if
    end function

    logical function associated_or_false(b) result(r)
        type(c_ptr), intent(in), optional :: b
        r = .false.
        if (present(b)) r = c_associated(b)
    end function

    subroutine count_down(n, i, p) bind(c)
        integer(c_int) :: n
        integer(c_int), optional :: i
        type(c_ptr), optional :: p
        n = 0
        do while (int_or_minus_one(i) > 0)
            i = i - 1
            n = n + 1
            if (n > 10) error stop 18
        end do
        do while (associated_or_false(p))
            p = c_null_ptr
            n = n + 1
            if (n > 20) error stop 19
        end do
    end subroutine

    subroutine forward(expect, i, d, l, z, s, p) bind(c)
        logical(c_bool), value :: expect
        integer(c_int), optional :: i
        real(c_double), optional :: d
        logical(c_bool), optional :: l
        complex(c_double_complex), optional :: z
        type(pair), optional :: s
        type(c_ptr), optional :: p
        logical :: e
        e = expect
        call take_int(i, e)
        call take_double(d, e)
        call take_bool(l, e)
        call take_complex(z, e)
        call take_pair(s, e)
        call take_cptr_in(p, e)
        call take_cptr_value(p, e)
        if (e) then
            if (int_or_minus_one(i) /= 5) error stop 15
        else
            if (int_or_minus_one(i) /= -1) error stop 16
        end if
    end subroutine
end module

program bindc_81
    use bindc_81_mod
    implicit none
    integer(c_int) :: i = 5
    real(c_double) :: d = 2.5_c_double
    logical(c_bool) :: l = .true.
    complex(c_double_complex) :: z = (1.0_c_double, 2.0_c_double)
    type(pair) :: s
    type(c_ptr) :: p
    integer(c_int), target :: t
    integer(c_int) :: n
    s = pair(3, 4)
    p = c_null_ptr
    call forward(.true._c_bool, i, d, l, z, s, p)
    if (i /= 5) error stop 17
    call forward(.false._c_bool)
    i = 3
    p = c_loc(t)
    call count_down(n, i, p)
    if (n /= 4 .or. i /= 0 .or. c_associated(p)) error stop 20
    call count_down(n)
    if (n /= 0) error stop 21
    print *, "ok"
end program
