! The program does not use the modules, so it does not call their initializers.
program coarrays_146
    implicit none
    interface
        subroutine coarrays_146_ext(r)
            integer, intent(out) :: r(5)
        end subroutine
    end interface
    integer :: r(5)

    call coarrays_146_ext(r)
    if (any(r /= [3, 9, 4, 0, 5])) error stop 1
    call coarrays_146_ext(r)
    if (any(r /= [4, 10, 4, 0, 5])) error stop 2
    sync all
end program
