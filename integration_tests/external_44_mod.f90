! A module that only global procedures in another file use, directly or
! through a module of that file; the main program in external_44.f90 does
! not use it (#17288).
module external_44_n
    implicit none
    type :: item_t
        character(len=2) :: name
        integer :: val
    end type item_t
    integer :: k = 5
    type(item_t) :: items(3) = item_t("it", 7)
contains
    integer function twice(i)
        integer, intent(in) :: i
        twice = 2*i
    end function twice
end module external_44_n
