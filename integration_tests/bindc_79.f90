! An absent optional dummy of a bind(c) procedure that is passed on to an
! optional dummy of a procedure that is not bind(c) is absent there too
module bindc_79_mod
    use iso_c_binding, only: c_int, c_char
    implicit none
contains
    subroutine check_scalar(b, expect)
        integer(c_int), optional :: b
        integer(c_int), intent(in) :: expect
        if (present(b) .neqv. (expect == 1)) error stop 1
        if (present(b)) then
            if (b /= 5) error stop 2
        end if
    end subroutine

    subroutine check_explicit(b, expect)
        integer(c_int), optional :: b(4)
        integer(c_int), intent(in) :: expect
        if (present(b) .neqv. (expect == 1)) error stop 3
        if (present(b)) then
            if (b(4) /= 4) error stop 4
        end if
    end subroutine

    subroutine check_assumed_size(b, expect)
        integer(c_int), optional :: b(*)
        integer(c_int), intent(in) :: expect
        if (present(b) .neqv. (expect == 1)) error stop 5
        if (present(b)) then
            if (b(2) /= 2) error stop 6
        end if
    end subroutine

    subroutine check_assumed_shape(b, expect)
        integer(c_int), optional :: b(:)
        integer(c_int), intent(in) :: expect
        if (present(b) .neqv. (expect == 1)) error stop 9
        if (present(b)) then
            if (size(b) /= 4) error stop 10
        end if
    end subroutine

    subroutine check_chars(b, expect)
        character(len=*), optional :: b(*)
        integer(c_int), intent(in) :: expect
        if (present(b) .neqv. (expect == 1)) error stop 7
        if (present(b)) then
            if (b(2) /= 'y') error stop 8
        end if
    end subroutine

    subroutine forward(expect, s, a, d, c) bind(c)
        integer(c_int), value :: expect
        integer(c_int), optional :: s, a(*), d(:)
        character(kind=c_char), optional :: c(*)
        call check_scalar(s, expect)
        call check_explicit(a, expect)
        call check_assumed_size(a, expect)
        call check_assumed_shape(d, expect)
        call check_explicit(d, expect)
        call check_assumed_size(d, expect)
        call check_chars(c, expect)
        call forward_from_internal()
    contains
        ! A dummy of the host is forwarded by host association
        subroutine forward_from_internal()
            call check_scalar(s, expect)
        end subroutine
    end subroutine
end module

program bindc_79
    use bindc_79_mod
    implicit none
    integer(c_int) :: x(4) = [1, 2, 3, 4]
    character(kind=c_char) :: c(3) = ['x', 'y', 'z']
    call forward(1, 5, x, x, c)
    call forward(0)
    print *, "ok"
end program
