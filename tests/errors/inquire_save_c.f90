program inquire_save_c
    ! The C backend declares a character variable without `static`, so a
    ! `save` variable of a procedure would lose its value between calls.
    implicit none
    call f()
    call f()
contains
    subroutine f()
        character(9), save :: acc
        inquire(unit=73, access=acc)
    end subroutine
end program
