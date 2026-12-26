! Saved coarrays that the main program does not see: of modules that only a
! subroutine in another file uses, and of a module procedure.
program coarrays_127
    implicit none
    interface
        subroutine coarrays_127_check()
        end subroutine
    end interface
    call coarrays_127_check()
end program
