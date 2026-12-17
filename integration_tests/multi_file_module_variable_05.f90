! Several source files on one command line: the main program uses a variable
! of a module; an external subroutine uses all of a second module but refers
! only to its constant, and the procedure of the second module calls a
! procedure of the first module (#20612)
program multi_file_module_variable_05
    use multi_file_module_variable_05_util, only: counter
    implicit none
    interface
        subroutine multi_file_module_variable_05_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_05_sub
    end interface
    integer :: r
    call multi_file_module_variable_05_sub(r)
    if (r /= 5) error stop 1
    if (counter /= 1) error stop 2
    print *, "ok"
end program multi_file_module_variable_05
