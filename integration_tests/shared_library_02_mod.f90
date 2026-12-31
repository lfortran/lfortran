module shared_library_02_mod
    implicit none
    integer, parameter :: n = 400000
    integer :: d(n)
    data d(3:n) /399998*3/
end module
