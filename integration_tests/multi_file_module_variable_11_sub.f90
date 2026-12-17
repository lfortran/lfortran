subroutine multi_file_module_variable_11_sub(r)
    use multi_file_module_variable_11_m, only: named, &
        multi_file_module_variable_11_plain
    implicit none
    integer, intent(out) :: r
    r = named() + multi_file_module_variable_11_plain()
end subroutine multi_file_module_variable_11_sub
