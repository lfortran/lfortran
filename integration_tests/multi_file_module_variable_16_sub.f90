subroutine multi_file_module_variable_16_sub(r)
    use multi_file_module_variable_16_m, only: sum_arr
    implicit none
    integer, intent(out) :: r
    integer :: x(5)
    x = [1, 2, 3, 4, 5]
    r = sum_arr(x(1:5:2))
end subroutine multi_file_module_variable_16_sub
