! An absent optional assumed-shape dummy of a bind(c) procedure that is passed
! on to an optional assumed-shape dummy of a procedure that is not bind(c),
! whose array dummies are given as a data pointer and extents, is absent there
module bindc_80_mod
    use iso_c_binding, only: c_int
    implicit none
contains
    subroutine check_in(b, expect)
        integer(c_int), optional, intent(in) :: b(:)
        integer(c_int), intent(in) :: expect
        if (present(b) .neqv. (expect == 1)) error stop 1
        if (present(b)) then
            if (size(b) /= 3) error stop 2
            if (b(1) /= 1 .or. b(3) /= 5) error stop 3
        end if
    end subroutine

    subroutine check_inout(b, expect)
        integer(c_int), optional, intent(inout) :: b(:)
        integer(c_int), intent(in) :: expect
        if (present(b) .neqv. (expect == 1)) error stop 4
        if (present(b)) then
            if (b(2) /= 3) error stop 5
            b(2) = 30
        end if
    end subroutine

    subroutine check_rank2(b, expect)
        integer(c_int), optional, intent(in) :: b(:, :)
        integer(c_int), intent(in) :: expect
        if (present(b) .neqv. (expect == 1)) error stop 6
        if (present(b)) then
            if (size(b, 1) /= 2 .or. size(b, 2) /= 2) error stop 7
            if (b(2, 2) /= 4) error stop 8
        end if
    end subroutine

    subroutine forward(expect, d, m) bind(c)
        integer(c_int), value :: expect
        integer(c_int), optional :: d(:), m(:, :)
        call check_in(d, expect)
        call check_inout(d, expect)
        call check_rank2(m, expect)
    end subroutine
end module

program bindc_80
    use bindc_80_mod
    implicit none
    integer(c_int) :: x(5) = [1, 2, 3, 4, 5]
    integer(c_int) :: y(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    call forward(1, x(1:5:2), y)
    if (x(3) /= 30) error stop 9
    x(3) = 3
    call forward(1, x(1:5:2), y)
    call forward(0)
    print *, "ok"
end program
