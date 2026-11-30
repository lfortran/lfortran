module loc_06_mod
    implicit none
contains
    function addr_of(v) result(r)
        integer, intent(in) :: v
        integer(8) :: r
        r = loc(v)
    end function
end module

program loc_06
    use loc_06_mod
    implicit none
    integer :: x, a(4)

    x = 1
    a = 0

    ! loc of a dummy is loc of the actual argument, also when the call is inlined
    if (addr_of(x) /= loc(x)) error stop 1
    if (addr_of(a(3)) - loc(a) /= 8) error stop 2
    if (inner(x) /= loc(x)) error stop 3
    if (inner(a(3)) - loc(a) /= 8) error stop 4

    print *, "OK"
contains
    function inner(v) result(r)
        integer, intent(in) :: v
        integer(8) :: r
        r = loc(v)
    end function
end program
