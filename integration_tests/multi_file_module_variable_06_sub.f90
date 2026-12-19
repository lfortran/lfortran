subroutine multi_file_module_variable_06_sub(r)
    use multi_file_module_variable_06_m, only: t
    implicit none
    integer, intent(out) :: r
    type(t) :: x
    r = x%a
end subroutine multi_file_module_variable_06_sub
