! Separately compiled module with a private saved coarray (stripped from its
! `.mod` interface) and a runtime-initialized array.
module coarrays_148_a
    implicit none
    integer, parameter :: n = 400000
    integer, private, save :: ca[*] = 11
    integer :: ga(n) = 5
contains
    integer function bump_ca()
        sync all
        ca = ca + this_image()
        sync all
        bump_ca = ca[1]
        sync all
    end function
end module
