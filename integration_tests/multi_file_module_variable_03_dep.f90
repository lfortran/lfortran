module multi_file_module_variable_03_q
    implicit none
    integer :: offset = 30
contains
    integer function add_offset(i)
        integer, intent(in) :: i
        add_offset = i + offset
    end function add_offset
end module multi_file_module_variable_03_q
