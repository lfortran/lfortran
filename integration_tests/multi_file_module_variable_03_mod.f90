module multi_file_module_variable_03_m
    implicit none
    integer, parameter :: answer = 42
    interface
        module integer function shifted(a)
            integer, intent(in) :: a
        end function shifted
    end interface
end module multi_file_module_variable_03_m
