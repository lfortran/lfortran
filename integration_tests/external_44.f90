! Global procedures that use a module defined only in a module file, which
! the main program does not use (#17288).
program external_44
    implicit none
    interface
        subroutine external_44_show(s)
            integer, intent(out) :: s
        end subroutine external_44_show
        subroutine external_44_sum(s)
            integer, intent(out) :: s
        end subroutine external_44_sum
    end interface
    integer :: s
    call external_44_sum(s)
    print *, s
    if (s /= 9) error stop
    call external_44_show(s)
    print *, s
    if (s /= 14) error stop
end program external_44
