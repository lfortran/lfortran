! Several source files on one command line: a file holds a module and external
! subroutines that use its variable, its constant and its procedure, and the
! main program in another file does not use the module (#17795, #13046)
program multi_file_module_variable_07
    implicit none
    interface
        subroutine multi_file_module_variable_07_type(ain, aout)
            integer, intent(in) :: ain
            integer, intent(out) :: aout
        end subroutine multi_file_module_variable_07_type
        subroutine multi_file_module_variable_07_no_type(ain, aout)
            integer, intent(in) :: ain
            integer, intent(out) :: aout
        end subroutine multi_file_module_variable_07_no_type
        subroutine multi_file_module_variable_07_ext(s)
            integer, intent(out) :: s
        end subroutine multi_file_module_variable_07_ext
    end interface
    integer :: a, b, s
    call multi_file_module_variable_07_no_type(5, a)
    call multi_file_module_variable_07_type(5, b)
    call multi_file_module_variable_07_ext(s)
    if (a /= 105) error stop 1
    if (b /= 205) error stop 2
    if (s /= 20) error stop 3
    print *, "ok"
end program multi_file_module_variable_07
