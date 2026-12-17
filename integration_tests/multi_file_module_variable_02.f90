! Several source files on one command line: an external subroutine calls
! procedures of a module that the main program does not use, implemented in
! a submodule of another file (#20612)
program multi_file_module_variable_02
    implicit none
    interface
        subroutine multi_file_module_variable_02_sub(r, n)
            integer, intent(out) :: r, n
        end subroutine multi_file_module_variable_02_sub
    end interface
    integer :: r, n
    call multi_file_module_variable_02_sub(r, n)
    if (r /= 16) error stop 1
    if (n /= 7) error stop 2
    print *, "ok"
end program multi_file_module_variable_02
