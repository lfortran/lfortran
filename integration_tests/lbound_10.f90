! LBOUND with a runtime DIM and non-default result kind for a BIND(C) character dummy.
program lbound_10
    use iso_c_binding, only: c_char, c_int, c_int64_t
    implicit none

    character(kind=c_char) :: a(-2:1)
    a = 'x'
    call check_bound(a, 1_c_int)
contains
    subroutine check_bound(a, dim) bind(c)
        character(kind=c_char), intent(in) :: a(-2:1)
        integer(c_int), value :: dim
        integer(c_int64_t) :: lower

        lower = lbound(a, dim, kind=c_int64_t)
        if (lower /= -2_c_int64_t) error stop
    end subroutine
end program
