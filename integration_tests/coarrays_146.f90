! The program does not use the modules, so their own object file initializes
! both their saved coarrays and their ordinary arrays at startup.
program coarrays_146
    implicit none
    interface
        subroutine coarrays_146_ext(r)
            integer, intent(out) :: r(7)
        end subroutine
    end interface
    integer :: r(7), me

    me = this_image()
    call coarrays_146_ext(r)
    if (any(r /= [11, 11, 3, 9, 4, 0, 5])) error stop 1
    call coarrays_146_ext(r)
    if (any(r /= [10 * me + 3, 10 * me + 3, 4, 10, 4, 0, 5])) error stop 2
    sync all
end program
