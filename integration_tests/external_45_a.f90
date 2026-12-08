! A module defined in a file of global procedures, which therefore defines
! it, used only by a global procedure of another file (external_45_b.f90);
! the main program in external_45.f90 does not use it (#17288).
module external_45_n
    implicit none
    type :: entry_t
        character(len=2) :: name
        integer :: val
    end type entry_t
    type(entry_t) :: entries(4) = entry_t("en", 5)
end module external_45_n

subroutine external_45_unused()
end subroutine external_45_unused
