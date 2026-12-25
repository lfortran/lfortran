module data_large_module_01_a
implicit none
integer :: a(400000)
real(8) :: s(200000)
data a /200000*3, 200000*4/
data s(7) /2.5d0/
end module

module data_large_module_01_b
use data_large_module_01_a, only: a, s
implicit none
private
public :: get
contains
    integer function get(i)
        integer, intent(in) :: i
        get = 10*a(i) + int(2*s(7))
    end function
end module

module data_large_module_01_c
use data_large_module_01_b
implicit none
contains
    integer function get2(i)
        integer, intent(in) :: i
        get2 = get(i)
    end function
end module

module data_large_module_01_d
implicit none
integer :: d(400000)
data d /400000*7/
end module
