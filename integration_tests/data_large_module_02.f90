! A C main program calls a procedure of a module with large (> 1 MB) DATA
! arrays, also with many separate values.
module data_large_module_02_mod
use iso_c_binding, only: c_int
implicit none
integer, parameter :: n = 400000
integer, private :: i
integer :: a(n), whole(n), sections(n)
data a /200000*3, 200000*4/
data (whole(i), i = 1, n) /n*5/
data sections(1:200000) /200000*6/, sections(200001:n) /200000*7/
contains
    integer(c_int) function get(i) bind(c, name="data_large_module_02_get")
        integer(c_int), value :: i
        get = 100*a(i) + 10*whole(i) + sections(i)
    end function
end module
