module multi_file_module_variable_01_m0
    implicit none
    integer :: counter = 10
contains
    subroutine increment(k)
        integer, intent(in) :: k
        counter = counter + k
    end subroutine increment
end module multi_file_module_variable_01_m0

module multi_file_module_variable_01_m1
    use multi_file_module_variable_01_m0, only: increment
    implicit none
    real :: x = 0.25
contains
    real function scaled(a)
        real, intent(in) :: a
        call increment(1)
        scaled = a * x
    end function scaled
end module multi_file_module_variable_01_m1

module multi_file_module_variable_01_m2
    implicit none
    integer :: shared = 3
end module multi_file_module_variable_01_m2
