subroutine multi_file_module_variable_08_sub(r)
    use multi_file_module_variable_08_m, only: tab, x
    implicit none
    integer, intent(out) :: r
    integer, parameter :: n = size(tab)
    r = n + size(tab) + kind(x)
end subroutine multi_file_module_variable_08_sub
