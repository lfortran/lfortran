! Under --logical-short-circuit, the reference to peek and the coindexed
! read in the right operands of .and. stay in the expression, so they happen
! only when me > 1, and the coindexed actual argument of peek is only read.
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
    if (me > 1 .and. x[me-1] > 0) print *, x[me-1]
end program
