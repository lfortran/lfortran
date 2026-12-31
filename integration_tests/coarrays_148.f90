! The program does not use either module, so startup constructors must
! initialize `ga` and `gb` without invoking `prif_init()` before `main()`.
program coarrays_148
    implicit none
    interface
        subroutine coarrays_148_ext(r)
            integer, intent(out) :: r(2)
        end subroutine
    end interface
    integer :: r(2)

    call coarrays_148_ext(r)
    if (any(r /= [5, 7])) error stop 1
    call coarrays_148_ext(r)
    if (any(r /= [6, 8])) error stop 2
    sync all
end program
