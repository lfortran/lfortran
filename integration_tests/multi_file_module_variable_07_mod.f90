module multi_file_module_variable_07_types
    implicit none
    type :: master_data
        integer :: idat = 200
    end type master_data
    type(master_data) :: masterdata
    integer, parameter :: value1 = 100
contains
    subroutine setv(a)
        integer, intent(out) :: a
        a = 20
    end subroutine setv
end module multi_file_module_variable_07_types

subroutine multi_file_module_variable_07_type(ain, aout)
    use multi_file_module_variable_07_types, only: masterdata
    implicit none
    integer, intent(in) :: ain
    integer, intent(out) :: aout
    aout = ain + masterdata%idat
end subroutine multi_file_module_variable_07_type

subroutine multi_file_module_variable_07_no_type(ain, aout)
    use multi_file_module_variable_07_types, only: value1
    implicit none
    integer, intent(in) :: ain
    integer, intent(out) :: aout
    aout = ain + value1
end subroutine multi_file_module_variable_07_no_type

subroutine multi_file_module_variable_07_ext(s)
    use multi_file_module_variable_07_types, only: setv
    implicit none
    integer, intent(out) :: s
    call setv(s)
end subroutine multi_file_module_variable_07_ext
