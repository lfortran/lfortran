submodule (multi_file_module_variable_04_m) multi_file_module_variable_04_s
    use multi_file_module_variable_04_q, only: add_offset
    implicit none
contains
    module integer function shifted(a)
        integer, intent(in) :: a
        shifted = add_offset(a)
    end function shifted
end submodule multi_file_module_variable_04_s
