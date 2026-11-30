program loc_03
    implicit none
    integer :: x, vals(6)
    integer, target :: tv(4)
    integer, pointer :: pa(:)
    integer(8) :: addrs(3), two(2)
    logical :: same(3)

    x = 1
    vals = 0
    tv = 0

    ! a whole array inside an array assignment is still one address
    addrs = loc(vals)
    if (any(addrs /= loc(vals(1)))) error stop 1
    addrs = loc(vals) + 4
    if (any(addrs /= loc(vals(2)))) error stop 2

    ! in an array expression with arrays of another size
    same = addrs == loc(vals) + 4
    if (.not. all(same)) error stop 3
    if (any(addrs /= loc(vals) + 4)) error stop 4
    if (count(addrs - loc(vals) == 4) /= 3) error stop 5

    ! as an element of an array constructor
    two = [loc(x), loc(vals)]
    if (two(1) /= loc(x)) error stop 6
    if (two(2) /= loc(vals(1))) error stop 7

    ! an array pointer
    pa => tv
    addrs = loc(pa)
    if (any(addrs /= loc(tv(1)))) error stop 8
    two = [loc(pa), loc(x)]
    if (two(1) /= loc(tv(1))) error stop 9
    if (two(2) /= loc(x)) error stop 10

    ! in an array expression passed to a procedure
    call all_zero(addrs - loc(tv))

    print *, "OK"
contains
    subroutine all_zero(d)
        integer(8), intent(in) :: d(:)
        if (size(d) /= 3) error stop 11
        if (any(d /= 0)) error stop 12
    end subroutine
end program
