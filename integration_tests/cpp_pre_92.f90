program cpp_pre_92
! A newline in the argument list of a function-like macro invocation is
! ordinary white space (C11 6.10.3p10): it is not copied into the replacement
implicit none
integer :: i, a(1)
#define f(x) x
#define sq(x) ((x)*(x))
#define add(a,b) ((a)+(b))
#define g2(x) [x]
i = f(1 +
2)
if (i /= 3) error stop 1
if (__LINE__ /= 13) error stop 2
i = sq(1 +
  2)
if (i /= 9) error stop 3
if (__LINE__ /= 17) error stop 4
i = add(1,
  2)
if (i /= 3) error stop 5
if (__LINE__ /= 21) error stop 6
a = g2(- 5
)
if (a(1) /= -5) error stop 7
if (__LINE__ /= 25) error stop 8
i = sq(sq(1 +
  1) +
  1) + add(
  2,
  3)
if (i /= 30) error stop 9
if (__LINE__ /= 32) error stop 10
#ifndef __GFORTRAN__
! A free-form continuation in an argument stays a continuation (the
! traditional-mode preprocessor of GFortran joins it into `1 + & 2`)
i = sq(1 + &
  2)
if (i /= 9) error stop 11
i = f(1 + & ! comment
  & 2)
if (i /= 3) error stop 12
if (__LINE__ /= 42) error stop 13
! A directive in a continued argument list is still a directive
#define CPP_PRE_92_X
i = f(1 + &
#ifdef CPP_PRE_92_X
  10 + &
#endif
  2)
if (i /= 13) error stop 14
i = f(1 + &
#ifndef CPP_PRE_92_X
  10 + &
#endif
  2)
if (i /= 3) error stop 15
if (__LINE__ /= 57) error stop 16
! A leading `&` continues the line, so the newline before it is kept
i = f(1 + &
  & 2 +
  3)
if (i /= 6) error stop 17
! A directive in an argument list without `&` (lines joined as by cpp)
#define CPP_PRE_92_Y
i = f(1 +
#ifdef CPP_PRE_92_Y
  100 +
#else
  200 +
#endif
  2)
if (i /= 103) error stop 18
if (__LINE__ /= 73) error stop 19
#endif
print *, "ok"
end program
