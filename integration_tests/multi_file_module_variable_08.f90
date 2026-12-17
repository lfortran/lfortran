! Several source files on one command line: the main program uses a variable
! of a module; an external subroutine refers to a second module only through
! inquiries evaluated at compile time, and the procedure of the second module
! calls a procedure of the first module (#20612)
program multi_file_module_variable_08
    use multi_file_module_variable_08_util, only: counter
    implicit none
    interface
        subroutine multi_file_module_variable_08_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_08_sub
    end interface
    integer :: r
    call multi_file_module_variable_08_sub(r)
    if (r /= 28) error stop 1
    if (counter /= 1) error stop 2
    print *, "ok"
end program multi_file_module_variable_08
