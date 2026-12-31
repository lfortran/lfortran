! Modules whose initializers need the coarray runtime, one for its own saved
! coarray and one for that of the module it uses, together with data that
! involves no coarray and has to be initialized without that runtime.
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
