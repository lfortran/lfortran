! The program uses neither module, and both modules hide saved coarrays from
! their `.mod` interfaces (one private module coarray, one procedure-local
! saved coarray). Each module's object file initializes both its ordinary
! data and its saved coarrays at startup.
program coarrays_148
    implicit none
    interface
        subroutine coarrays_148_ext(r)
            integer, intent(out) :: r(4)
        end subroutine
    end interface
    integer :: r(4)

    call coarrays_148_ext(r)
    if (any(r /= [5, 7, 12, 21])) error stop 1
    call coarrays_148_ext(r)
    if (any(r /= [6, 8, 13, 22])) error stop 2
    sync all
end program
