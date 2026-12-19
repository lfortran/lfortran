module multi_file_module_variable_09_m
    use iso_c_binding, only: c_int
    implicit none
    integer(c_int), bind(c, name="multi_file_module_variable_09_cvar") :: cvar = 3
end module multi_file_module_variable_09_m
