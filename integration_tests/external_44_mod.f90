! A module that only global procedures in another file use, directly or
! through a module of that file; the main program in external_44.f90 does
! not use it (#17288).
module external_44_n
    implicit none
    integer :: k = 5
    integer, target :: t = 7
    integer, pointer :: pt => t
contains
    integer function twice(i)
        integer, intent(in) :: i
        twice = 2*i
    end function twice
end module external_44_n
