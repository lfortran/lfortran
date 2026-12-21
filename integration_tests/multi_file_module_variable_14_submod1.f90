submodule (multi_file_module_variable_14_m) multi_file_module_variable_14_s1
    implicit none
    integer :: offset = 10
contains
    integer function add_offset(x)
        integer, intent(in) :: x
        add_offset = x + offset
    end function add_offset
end submodule multi_file_module_variable_14_s1
