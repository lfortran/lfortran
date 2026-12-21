! Several source files on one command line: the main program defines the root
! module before its nested submodule chain, so the child submodule pulls in
! its parent submodule without recompiling the root module
program multi_file_module_variable_14
    use multi_file_module_variable_14_m, only: k, bump
    implicit none
    integer :: r
    call bump(r)
    if (k /= 6) error stop 1
    if (r /= 16) error stop 2
    print *, "ok"
end program multi_file_module_variable_14
