! Several source files on one command line: an external subroutine calls an
! assumed-shape procedure of a module the main program does not use with a
! non-contiguous array slice (#20612)
program multi_file_module_variable_16
    implicit none
    interface
        subroutine multi_file_module_variable_16_sub(r)
            integer, intent(out) :: r
        end subroutine multi_file_module_variable_16_sub
    end interface
    integer :: r
    call multi_file_module_variable_16_sub(r)
    if (r /= 9) error stop 1
    print *, "ok"
end program multi_file_module_variable_16
