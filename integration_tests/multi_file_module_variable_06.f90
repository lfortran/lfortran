! Several source files on one command line: the main program uses a variable
! of a module; an external subroutine uses only a component of a type of a
! second module, whose type-bound procedure calls a procedure of the first
! module (#20612)
program multi_file_module_variable_06
    use multi_file_module_variable_06_util, only: counter
    implicit none
    interface
        subroutine multi_file_module_variable_06_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_06_sub
    end interface
    integer :: r
    call multi_file_module_variable_06_sub(r)
    if (r /= 5) error stop 1
    if (counter /= 1) error stop 2
    print *, "ok"
end program multi_file_module_variable_06
