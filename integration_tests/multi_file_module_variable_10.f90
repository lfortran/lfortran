! Several source files on one command line: an external subroutine uses a
! module whose name extends the name of a module the main program uses
! (#20612)
program multi_file_module_variable_10
    use multi_file_module_variable_10_m, only: xa
    implicit none
    interface
        subroutine multi_file_module_variable_10_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_10_sub
    end interface
    integer :: r
    call multi_file_module_variable_10_sub(r)
    if (r /= 4) error stop 1
    if (xa /= 3) error stop 2
    print *, "ok"
end program multi_file_module_variable_10
