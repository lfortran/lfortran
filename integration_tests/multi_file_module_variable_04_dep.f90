module multi_file_module_variable_04_q0
    implicit none
    integer :: base = 20
end module multi_file_module_variable_04_q0

module multi_file_module_variable_04_q
    use multi_file_module_variable_04_q0, only: base
    implicit none
    integer :: offset = 10
contains
    integer function add_offset(i)
        integer, intent(in) :: i
        offset = offset + 1
        add_offset = i + offset + base
    end function add_offset
end module multi_file_module_variable_04_q
