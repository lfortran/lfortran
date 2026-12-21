! Several source files on one command line: the main program uses a module
! before its submodule file appears on the command line, so the main program's
! object defines the root module while the submodule procedure stays missing
program multi_file_module_variable_12
    use multi_file_module_variable_12_m, only: k, bump
    implicit none
    integer :: r
    call bump(r)
    if (k /= 6) error stop 1
    if (r /= 16) error stop 2
    print *, "ok"
end program multi_file_module_variable_12
