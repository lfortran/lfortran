! Submodule listed after the main program on the command line, so the main
! program's object defines the root module while this submodule stays missing
submodule (multi_file_module_variable_12_m) multi_file_module_variable_12_s
    implicit none
contains
    module subroutine bump(r)
        integer, intent(out) :: r
        k = k + 1
        r = k + 10
    end subroutine bump
end submodule multi_file_module_variable_12_s
