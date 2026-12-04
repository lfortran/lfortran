program cpp_pre_85
! A # that follows other text on its line does not start a preprocessing
! directive, in a skipped group as well as in Fortran strings and comments
implicit none
integer :: r
character(len=12) :: s
r = 0
#if 0
c #endif
r = r + 100
c #else
c #elif 1
c #if 1
c #ifdef Q
c #ifndef Q
c #define Q 1
c #undef P
x #include "missing.h"
x #error boo
x # 100
#else
r = r + 1
#endif
#ifdef Q
error stop 1
#endif
s = "a #endif" ! #else
if (s /= "a #endif") error stop 2
r = r + 2 ! #if 0
r = r + &
#ifdef Q
100
#else
4
#endif
if (__LINE__ /= 36) error stop 3
if (r /= 7) error stop 4
print *, r
end program
