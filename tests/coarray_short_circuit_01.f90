! Under --logical-short-circuit, the reference to peek in the right operand
! of .and. stays in the expression, so it happens only when me > 1, and its
! coindexed actual argument is only read.
module coarray_short_circuit_01_m
    implicit none
contains
    integer function peek(v)
        integer :: v
        peek = v
    end function
end module

program coarray_short_circuit_01
    use coarray_short_circuit_01_m
    implicit none
    integer :: x[*], me
    me = this_image()
    x = 10*me
    sync all
    if (me > 1 .and. peek(x[me-1]) > 0) print *, x
end program
