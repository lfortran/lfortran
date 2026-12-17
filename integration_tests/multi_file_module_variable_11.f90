! Several source files on one command line: an external subroutine calls
! BIND(C) procedures of a module that the main program does not use (#20612)
program multi_file_module_variable_11
    implicit none
    interface
        subroutine multi_file_module_variable_11_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_11_sub
    end interface
    integer :: r
    call multi_file_module_variable_11_sub(r)
    if (r /= 43) error stop 1
    print *, "ok"
end program multi_file_module_variable_11
