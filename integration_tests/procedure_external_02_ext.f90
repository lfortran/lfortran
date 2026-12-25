subroutine scale_it(x)
implicit none
real, intent(inout) :: x
x = 10*x
end subroutine
real function triple(x)
implicit none
real, intent(in) :: x
triple = 3*x
end function
real function explicit_triple(x)
implicit none
real, intent(in) :: x
explicit_triple = 3*x
end function
integer(c_int) function defined_here(i) bind(c, name="procedure_external_02_c")
use iso_c_binding, only: c_int
implicit none
integer(c_int), value :: i
defined_here = i + 7
end function
subroutine apply(s, x)
implicit none
procedure() :: s
real, intent(inout) :: x
call s(x)
end subroutine
