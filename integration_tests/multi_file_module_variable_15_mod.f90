module multi_file_module_variable_15_m1
    implicit none
contains
    integer function sum_arr(a) result(res)
        integer, intent(in) :: a(:)
        res = sum(a)
    end function sum_arr
end module multi_file_module_variable_15_m1

module multi_file_module_variable_15_m2
    implicit none
contains
    integer function sum_opt_before(bias, a) result(res)
        integer, optional, intent(in) :: bias
        integer, intent(in) :: a(:)
        res = sum(a)
        if (present(bias)) res = res + bias
    end function sum_opt_before
end module multi_file_module_variable_15_m2

module multi_file_module_variable_15_m3
    implicit none
contains
    integer function sum_opt_arr(a) result(res)
        integer, optional, intent(in) :: a(:)
        if (present(a)) then
            res = sum(a)
        else
            res = 0
        end if
    end function sum_opt_arr
end module multi_file_module_variable_15_m3
