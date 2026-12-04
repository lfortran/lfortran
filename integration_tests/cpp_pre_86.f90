program cpp_pre_86
! A /* */ comment between # and the directive name, or between the name
! and its first argument, separates them like a blank
implicit none
integer :: r
r = 0
#define/**/A 1
#/**/define B 2
# /* c */ define/* a
 b */C 4
#/**/ifdef/**/A
r = r + A
#/**/else
error stop 1
#/**/endif
#ifndef/**/D
r = r + B
#else
error stop 2
#endif
#undef/**/B
#ifdef B
error stop 3
#endif
#if/**/1
r = r + C
#elif/**/1
error stop 4
#endif
#/**/if 0
error stop 5
#/**/elif 1
r = r + 8
#endif
#if 0
#ifdef/**/A
#else
#endif
#/**/if 1
#/**/endif
error stop 6
#/**/else
r = r + 16
#endif
if (__LINE__ /= 45) error stop 7
if (r /= 31) error stop 8
print *, r
end program
