! Several source files on one command line: an external subroutine calls a
! procedure of a module that the main program does not use, implemented in a
! submodule of another file that uses modules nothing else uses (#20612)
program multi_file_module_variable_04
    implicit none
    interface
        subroutine multi_file_module_variable_04_sub(r, n)
            integer, intent(out) :: r, n
        end subroutine multi_file_module_variable_04_sub
    end interface
    integer :: r, n
    call multi_file_module_variable_04_sub(r, n)
    if (r /= 42) error stop 1
    if (n /= 33) error stop 2
    print *, "ok"
end program multi_file_module_variable_04
