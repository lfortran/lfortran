program coarrays_80
    ! STOP is lowered to prif_stop: the program ends at the STOP statement,
    ! with exit status 0, and the statements after it are not run.
    implicit none
    integer :: me
    me = this_image()
    sync all
    if (me < 0) stop "never"
    call finish()
    error stop 2
contains
    subroutine finish()
        print *, "ok"
        stop 0
    end subroutine
end program
