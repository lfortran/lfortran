module multi_file_module_variable_08_m
    use multi_file_module_variable_08_util, only: seven
    implicit none
    integer :: tab(10)
    real(8) :: x
contains
    integer function from_util()
        from_util = seven()
    end function from_util
end module multi_file_module_variable_08_m
