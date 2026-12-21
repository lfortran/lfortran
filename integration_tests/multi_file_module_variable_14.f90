! Nested submodule listed after the main program and parent submodule on the
! command line, pulling in the parent submodule without recompiling the root
submodule (multi_file_module_variable_14_m:multi_file_module_variable_14_s1) multi_file_module_variable_14_s2
    implicit none
contains
    module subroutine bump(r)
        integer, intent(out) :: r
        k = k + 1
        r = add_offset(k)
    end subroutine bump
end submodule multi_file_module_variable_14_s2
