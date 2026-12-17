! Several source files on one command line: an external subroutine uses an
! initialized BIND(C) variable of a module that the main program does not use
! (#20612)
program multi_file_module_variable_09
    implicit none
    interface
        subroutine multi_file_module_variable_09_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_09_sub
    end interface
    integer :: r
    call multi_file_module_variable_09_sub(r)
    if (r /= 3) error stop 1
    print *, "ok"
end program multi_file_module_variable_09
