module multi_file_module_variable_05_m
    use multi_file_module_variable_05_util, only: seven
    implicit none
    integer, parameter :: answer = 5
contains
    integer function from_util()
        from_util = seven()
    end function from_util
end module multi_file_module_variable_05_m
