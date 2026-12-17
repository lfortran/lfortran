! Several source files on one command line: an external subroutine uses only
! a constant of a module that the main program does not use; a submodule of
! that module, in another file, uses a module that nothing else uses (#20612)
program multi_file_module_variable_03
    implicit none
    interface
        subroutine multi_file_module_variable_03_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_03_sub
    end interface
    integer :: r
    call multi_file_module_variable_03_sub(r)
    if (r /= 42) error stop 1
    print *, "ok"
end program multi_file_module_variable_03
