! Several source files on one command line: an external subroutine uses only
! a variable of a module that has unused sibling submodules, one of which
! calls a procedure of a module that the main program uses
program multi_file_module_variable_13
    use multi_file_module_variable_13_util, only: counter
    implicit none
    interface
        subroutine multi_file_module_variable_13_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_13_sub
    end interface
    integer :: r
    call multi_file_module_variable_13_sub(r)
    if (counter /= 1) error stop 1
    if (r /= 7) error stop 2
    print *, "ok"
end program multi_file_module_variable_13
