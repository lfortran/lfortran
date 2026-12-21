module multi_file_module_variable_16_m
    implicit none
contains
    integer function sum_arr(a) result(res)
        integer, intent(in) :: a(:)
        res = sum(a)
    end function sum_arr
end module multi_file_module_variable_16_m
