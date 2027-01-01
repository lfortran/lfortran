! Separately compiled module that uses `coarrays_148_a`, declares a
! runtime-initialized array, and has a procedure-local saved coarray
! (also omitted from its `.mod` interface).
module coarrays_148_b
    use coarrays_148_a, only: ga, n
    implicit none
    integer :: gb(n) = 7
contains
    integer function bump_local()
        integer, save :: loc[*] = 20
        sync all
        loc = loc + this_image()
        sync all
        bump_local = loc[1]
        sync all
    end function
end module
