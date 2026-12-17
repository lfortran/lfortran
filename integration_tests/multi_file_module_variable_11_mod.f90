module multi_file_module_variable_11_m
    use iso_c_binding, only: c_int
    implicit none
contains
    integer(c_int) function named() bind(c, name="multi_file_module_variable_11_named")
        named = 42
    end function named
    integer(c_int) function multi_file_module_variable_11_plain() bind(c)
        multi_file_module_variable_11_plain = 1
    end function multi_file_module_variable_11_plain
end module multi_file_module_variable_11_m
