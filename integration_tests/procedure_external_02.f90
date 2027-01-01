! External procedures declared by procedure declaration statements in a module
! and in a program, defined in another file (#16242, #12829, #20280).
program procedure_external_02
use procedure_external_02_mod
implicit none
procedure() :: apply
procedure(iface), pointer :: p
procedure(real), pointer :: q
real :: x
x = 1
call scale_it(x)
if (x /= 10) error stop 1
call apply(scale_it, x)
if (x /= 100) error stop 2
if (triple(2.) /= 6 .or. call_triple(3.) /= 9) error stop 3
p => triple
if (p(4.) /= 12) error stop 4
q => triple
if (q(5.) /= 15) error stop 5
p => explicit_triple
if (p(6.) /= 18) error stop 6
if (from_c(1) /= 8) error stop 7
print *, "ok"
end program
