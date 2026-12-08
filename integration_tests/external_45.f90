! A global procedure that uses a module defined with the global procedures of
! another file, which the main program does not use (#17288).
program external_45
    implicit none
    interface
        subroutine external_45_total(s)
            integer, intent(out) :: s
        end subroutine external_45_total
    end interface
    integer :: s
    call external_45_total(s)
    print *, s
    if (s /= 20) error stop
end program external_45
