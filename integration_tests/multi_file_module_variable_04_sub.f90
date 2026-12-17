subroutine multi_file_module_variable_04_sub(r, n)
    use multi_file_module_variable_04_m, only: shifted
    implicit none
    integer, intent(out) :: r, n
    r = shifted(11)
    n = shifted(1)
end subroutine multi_file_module_variable_04_sub
