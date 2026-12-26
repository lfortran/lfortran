! The main program reaches the large (> 1 MB) DATA arrays of modules only
! through other modules and an external procedure, which are in other files.
program data_large_module_01
use data_large_module_01_c, only: get2
implicit none
interface
    subroutine data_large_module_01_ext(i, r)
        integer, intent(in) :: i
        integer, intent(out) :: r
    end subroutine
end interface
integer :: r
if (get2(1) /= 35) error stop 1
if (get2(400000) /= 45) error stop 2
call data_large_module_01_ext(1, r)
if (r /= 7) error stop 3
call data_large_module_01_ext(400000, r)
if (r /= 7) error stop 4
end program
