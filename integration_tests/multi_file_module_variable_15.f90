! Several source files on one command line: an external subroutine makes
! contiguous calls to assumed-shape procedures (including with optional
! arguments) of modules that the main program does not use (#20612)
program multi_file_module_variable_15
    implicit none
    interface
        subroutine multi_file_module_variable_15_sub(r1, r2, r3)
            integer, intent(out) :: r1, r2, r3
        end subroutine multi_file_module_variable_15_sub
    end interface
    integer :: r1, r2, r3
    call multi_file_module_variable_15_sub(r1, r2, r3)
    if (r1 /= 6) error stop 1
    if (r2 /= 16) error stop 2
    if (r3 /= 6) error stop 3
    print *, "ok"
end program multi_file_module_variable_15
