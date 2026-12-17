subroutine multi_file_module_variable_02_sub(r, n)
    use multi_file_module_variable_02_m, only: k, bump, twice
    implicit none
    integer, intent(out) :: r, n
    call bump(r)
    n = twice(k) - k + 1
end subroutine multi_file_module_variable_02_sub
