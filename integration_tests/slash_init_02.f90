module slash_init_02_mod
implicit none
integer, parameter :: m = 4
integer mv(m) /m*6/
end module

program slash_init_02
use slash_init_02_mod, only: mv
implicit none
integer, parameter :: n = 3, k0 = 0, k1 = 1, k2 = 2

! Old-style (slash) initialization with repeat counts r*c
integer b(3) /3*1/
integer a(n) /n*2/
integer c(5) /2*1, 5, 2*7/
integer d(n) /k1, 2*k1/
real r(4) /2*1.5, 2*2.0/
character(2) s(3) /3*'ab'/
logical l(3) /3*.true./
integer i /1*5/
integer j /k1*5/
integer e0(2) /k0*9, 1, 2/
integer neg(3) /3*-1/
integer e(2) /2*7/, f(3) /3*8/
complex z(2) /2*(1.0, 2.0)/
integer tab(16) /3*k0, k1, 4*k0, k2, n*k0, 4*k0/

if (any(b /= 1)) error stop
if (any(a /= 2)) error stop
if (any(c /= [1, 1, 5, 7, 7])) error stop
if (any(d /= [1, 1, 1])) error stop
if (any(r /= [1.5, 1.5, 2.0, 2.0])) error stop
if (any(s /= 'ab')) error stop
if (.not. all(l)) error stop
if (i /= 5) error stop
if (j /= 5) error stop
if (any(e0 /= [1, 2])) error stop
if (any(neg /= -1)) error stop
if (any(e /= 7)) error stop
if (any(f /= 8)) error stop
if (any(z /= (1.0, 2.0))) error stop
if (tab(4) /= 1 .or. tab(9) /= 2) error stop
if (count(tab /= 0) /= 2) error stop
if (any(mv /= 6)) error stop
call sub()
print *, "All tests passed"

contains

    subroutine sub()
    integer w(2) /2*3/
    if (any(w /= 3)) error stop
    end subroutine

end program
