subroutine data_large_module_01_ext(i, r)
use data_large_module_01_d, only: d
implicit none
integer, intent(in) :: i
integer, intent(out) :: r
r = d(i)
end subroutine
