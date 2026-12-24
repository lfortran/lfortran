program implicit_typing_intrinsic_arg_01
! A name in an INTRINSIC statement is a procedure, not an implicitly typed
! variable, so it can be an actual argument.
intrinsic sin, tan, dcos
external apply
real :: r
double precision :: d
call apply(sin, 0.5, r)
if (abs(r - sin(0.5)) > 1e-6) error stop
call apply(tan, 0.5, r)
if (abs(r - tan(0.5)) > 1e-6) error stop
call dapply(dcos, 0.5d0, d)
if (abs(d - cos(0.5d0)) > 1d-12) error stop
end program

subroutine apply(f, x, r)
real :: f, x, r, t
t = x
r = f(t)
end subroutine

subroutine dapply(f, x, r)
double precision :: f, x, r, t
t = x
r = f(t)
end subroutine
