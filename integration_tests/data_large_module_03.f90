! A C main program calls a procedure that uses modules with large (> 1 MB)
! arrays initialized in declarations and by DATA, without separate compilation.
module data_large_module_03_a
    implicit none
    integer, parameter :: n = 400000
    integer :: a(n) = 5
    integer :: d(n)
    data d(3:n) /399998*3/
end module

module data_large_module_03_b
    use iso_c_binding, only: c_int
    use data_large_module_03_a
    implicit none
    integer :: b(n) = 7
contains
    integer(c_int) function get(i) bind(c, name="data_large_module_03_get")
        integer(c_int), value :: i
        get = 100*a(i) + 10*b(i) + d(i)
        a(i) = 0
    end function
end module
