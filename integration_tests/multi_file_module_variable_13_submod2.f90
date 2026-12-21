submodule (multi_file_module_variable_13_m) multi_file_module_variable_13_s2
    use multi_file_module_variable_13_util, only: seven
    implicit none
contains
    module integer function f2()
        f2 = seven()
    end function f2
end submodule multi_file_module_variable_13_s2
