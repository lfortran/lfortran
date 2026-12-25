! Dummy arguments that are procedures only because they are referenced as
! functions or called, in procedures with ENTRY statements.
function apply_first(f, x)
apply_first = f(x)
return
entry apply_second(g, x)
apply_second = g(x) + 1
end function

subroutine no_arguments
double precision fun, x(*), total, d
entry sum_values(n, x, fun, total)
total = 0
do j = 1, n
    d = fun(x(j))
    total = total + d
end do
return
entry call_it(sub, n)
call sub(n)
end subroutine

real function square(x)
square = x*x
end function

double precision function dsquare(x)
double precision x
dsquare = x*x
end function

subroutine add_five(n)
n = n + 5
end subroutine

program entry_dummy_procedure_01
external square, dsquare, add_five
double precision dsquare, a(2), total
data a /1d0, 3d0/
if (abs(apply_first(square, 2.) - 4) > 1e-6) error stop
if (abs(apply_second(square, 3.) - 10) > 1e-6) error stop
call sum_values(2, a, dsquare, total)
if (abs(total - 10) > 1d-12) error stop
k = 2
call call_it(add_five, k)
if (k /= 7) error stop
end program
