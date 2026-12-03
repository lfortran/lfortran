program cpp_pre_35
! In #if and #elif, any nonzero value (including a negative one) is true
implicit none
#define NEG -3
#define ZERO 0
integer :: r
r = 0
#if -1
r = r + 1
#else
error stop 1
#endif
#if -1 && 1
r = r + 1
#else
error stop 2
#endif
#if 0
error stop 3
#elif -1
r = r + 1
#else
error stop 4
#endif
#if 0 || -1
r = r + 1
#else
error stop 5
#endif
#if -1 || 0
r = r + 1
#else
error stop 6
#endif
#if 1 && -2
r = r + 1
#else
error stop 7
#endif
#if (0 - 5)
r = r + 1
#else
error stop 8
#endif
#if 2 - 3
r = r + 1
#else
error stop 9
#endif
#if NEG
r = r + 1
#else
error stop 10
#endif
#if NEG && NEG
r = r + 1
#else
error stop 11
#endif
#if (-1 && 1) == 1
r = r + 1
#else
error stop 12
#endif
#if (0 || -7) == 1
r = r + 1
#else
error stop 13
#endif
#if -1 && 0
error stop 14
#endif
#if 0 && -1
error stop 15
#endif
#if ZERO || ZERO
error stop 16
#endif
#if !NEG
error stop 17
#endif
#if 0
error stop 18
#elif 0
error stop 19
#elif NEG
r = r + 1
#endif
if (r /= 13) error stop 20
print *, r
end program
