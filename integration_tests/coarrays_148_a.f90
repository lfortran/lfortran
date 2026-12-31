! Separately compiled module with a private saved coarray (stripped from its
! `.mod` interface) and a coarray-free runtime-initialized array.
module coarrays_148_a
    implicit none
    integer, parameter :: n = 400000
    integer, private, save :: ca[*] = 11
    integer :: ga(n) = 5
contains
    integer function get_ca()
        get_ca = ca
    end function
end module
