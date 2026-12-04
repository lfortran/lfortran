program cpp_pre_61
! A function-like macro name at the end of a macro replacement takes its
! arguments from the source text after the invocation (C11 6.10.3.4p1)
implicit none
#define EMPTY
#define h g
#define g(a) a+1
#define k(a) a*m
#define m(a) (a)
#define id(x) x
#define f2(x) (x+10)
#define p(a) a*q
#define q(b) b+r
#define r(c) c
integer :: fx(2), g2
fx = [7, 8]
g2 = 5
#define fx(x) (x+100)
#define gx() fx EMPTY (1)
#define fa(a) a*g2
#define g2(a) fa(a)
#define ok f2
if (h(5) /= 6) error stop 1
if (k(2)(9) /= 18) error stop 2
if (id(f2)(3) /= 13) error stop 3
if (p(2)(3)(4) /= 10) error stop 4
if (h (5) /= 6) error stop 5
! The name `fx` is followed by `EMPTY`, not by `(`, so it is not replaced
if (gx() /= 7) error stop 6
#ifndef __GFORTRAN__
! The traditional-mode preprocessor of GFortran differs from ISO C here
! `fa(2)` gives `2*g2`, then `g2(9)` gives `fa(9)`, in which `g2` is not
! replaced again: `2*9*g2`
if (fa(2)(9) /= 90) error stop 7
! The argument `ok EMPTY` is replaced by `f2`, which then takes `(4)`
if (id(ok EMPTY)(4) /= 14) error stop 8
#endif
print *, "ok"
end program
