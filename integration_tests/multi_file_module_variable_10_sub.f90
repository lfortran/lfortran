subroutine multi_file_module_variable_10_sub(r)
    use multi_file_module_variable_10_m_b, only: y
    implicit none
    integer, intent(out) :: r
    r = y
end subroutine multi_file_module_variable_10_sub
