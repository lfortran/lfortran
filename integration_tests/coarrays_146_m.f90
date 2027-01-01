! Modules with a saved coarray, a pointer initialized to that coarray, and
! ordinary DATA and declaration-initialized arrays, compiled separately from a
! main program that uses neither module.
module coarrays_146_a
    implicit none
    integer, parameter :: n = 400000
    integer, target, save :: ca[*] = 11
    integer, pointer :: pa => ca
    integer :: ga(n)
    data ga /n*3/
    integer :: gd(n) = 9
end module

module coarrays_146_b
    use coarrays_146_a, only: ca, n
    implicit none
    integer :: gb(n), gc(n) = 5
    data gb(7) /4/
end module
