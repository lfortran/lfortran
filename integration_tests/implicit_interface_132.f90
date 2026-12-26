! `f` turns out to be a procedure only after a call has passed it
module implicit_interface_132_m
implicit none
contains
real function twice(x)
real, intent(in) :: x
twice = 2*x
end function

subroutine apply(f, r)
interface
    real function f(x)
    real, intent(in) :: x
    end function
end interface
real, intent(out) :: r
r = f(3.0)
end subroutine

subroutine declared_real(f, r)
real :: f
real, intent(out) :: r
call apply(f, r)
r = r + f(1.0)
end subroutine

subroutine declared_external(f, r)
external f
real f
real, intent(out) :: r
call apply(f, r)
r = r + f(1.0)
end subroutine
end module

program implicit_interface_132
use implicit_interface_132_m
implicit none
real :: r
call declared_real(twice, r)
if (abs(r - 8) > 1e-6) error stop
call declared_external(twice, r)
if (abs(r - 8) > 1e-6) error stop
end program
