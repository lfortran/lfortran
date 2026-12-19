! Several source files on one command line: an external subroutine uses
! modules of another file that the main program does not use (#20612)
program multi_file_module_variable_01
    use multi_file_module_variable_01_m2, only: shared
    implicit none
    interface
        subroutine multi_file_module_variable_01_sub(y, n, s)
            real, intent(out) :: y
            integer, intent(out) :: n, s
        end subroutine multi_file_module_variable_01_sub
    end interface
    real :: y
    integer :: n, s
    call multi_file_module_variable_01_sub(y, n, s)
    if (abs(y - 1.25) > 1e-6) error stop 1
    if (n /= 11) error stop 2
    if (s /= 3) error stop 3
    if (shared /= 4) error stop 4
    print *, "ok"
end program multi_file_module_variable_01
