module multi_file_module_variable_13_m
    implicit none
    integer :: k = 5
    interface
        module integer function f1()
        end function f1
        module integer function f2()
        end function f2
    end interface
end module multi_file_module_variable_13_m
