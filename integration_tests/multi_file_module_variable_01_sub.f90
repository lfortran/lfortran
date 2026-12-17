subroutine multi_file_module_variable_01_sub(y, n, s)
    use multi_file_module_variable_01_m0, only: counter
    use multi_file_module_variable_01_m1, only: x, scaled
    use multi_file_module_variable_01_m2, only: shared
    implicit none
    real, intent(out) :: y
    integer, intent(out) :: n, s
    y = scaled(4.0) + x
    n = counter
    s = shared
    shared = shared + 1
end subroutine multi_file_module_variable_01_sub
