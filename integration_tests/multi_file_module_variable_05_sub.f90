subroutine multi_file_module_variable_05_sub(r)
    use multi_file_module_variable_05_m, only: answer
    implicit none
    integer, intent(out) :: r
    r = answer
end subroutine multi_file_module_variable_05_sub
