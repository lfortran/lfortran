subroutine multi_file_module_variable_09_sub(r)
    use multi_file_module_variable_09_m, only: cvar
    implicit none
    integer, intent(out) :: r
    r = cvar
end subroutine multi_file_module_variable_09_sub
