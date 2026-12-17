! An external procedure without an explicit type has the implicit type of its
! name, but it can still be a subroutine: it can be the target of a
! procedure pointer with a subroutine interface.
module implicit_interface_126_m
implicit none
abstract interface
    subroutine sub_iface(x)
    real, intent(inout) :: x(3)
    end subroutine
    real function fn_iface(x)
    real, intent(in) :: x
    end function
end interface
end module

subroutine run(a, r)
use implicit_interface_126_m
external u, f
procedure(sub_iface), pointer :: ps
procedure(fn_iface), pointer :: pf
real :: a(3), r
ps => u
call ps(a)
pf => f
r = pf(2.0)
end subroutine

subroutine run2(a)
interface
    subroutine iface(x)
    real :: x(3)
    end subroutine
end interface
external u
procedure(iface), pointer :: pp
real :: a(3)
pp => u
call pp(a)
end subroutine

program implicit_interface_126
real :: a(3), r
a = 0
call run(a, r)
if (abs(a(1) - 1) > 1e-6) error stop
if (abs(r - 4) > 1e-6) error stop
call run2(a)
if (abs(a(1) - 2) > 1e-6) error stop
print *, a(1), r
end program

subroutine u(x)
real, intent(inout) :: x(3)
x(1) = x(1) + 1
end subroutine

real function f(x)
real, intent(in) :: x
f = x * x
end function
