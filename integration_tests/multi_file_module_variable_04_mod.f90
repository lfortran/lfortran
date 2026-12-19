module multi_file_module_variable_04_m
    implicit none
    interface
        module integer function shifted(a)
            integer, intent(in) :: a
        end function shifted
    end interface
end module multi_file_module_variable_04_m
