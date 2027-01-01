module shared_library_02_mod
    implicit none
    type :: t
        integer :: k = 4
        character(len=4) :: s = "dflt"
    end type
    integer, parameter :: n = 400000
    type(t) :: x(2) = t(7, "abc")
    type(t) :: y
    integer :: a(n) = 5
    integer :: d(n)
    data d(3:n) /399998*3/
end module
