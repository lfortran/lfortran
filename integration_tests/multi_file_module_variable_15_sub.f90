subroutine multi_file_module_variable_15_sub(r1, r2, r3)
    use multi_file_module_variable_15_m1, only: sum_arr
    use multi_file_module_variable_15_m2, only: sum_opt_before
    use multi_file_module_variable_15_m3, only: sum_opt_arr
    implicit none
    integer, intent(out) :: r1, r2, r3
    integer :: x(3)
    x = [1, 2, 3]
    r1 = sum_arr(x)
    r2 = sum_opt_before(10, x)
    r3 = sum_opt_arr(x)
end subroutine multi_file_module_variable_15_sub
