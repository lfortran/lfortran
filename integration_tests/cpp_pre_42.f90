program cpp_pre_42
! A division by zero in an #if operand that is not evaluated is not an
! error, and dividing the most negative value by -1 wraps around as in cpp
implicit none
#define ZERO 0
integer :: r
r = 0
#if 1 || (1/0)
r = r + 1
#else
error stop 1
#endif
#if 0 && (1/0)
error stop 2
#else
r = r + 1
#endif
#if 1 || 1 % 0
r = r + 1
#else
error stop 3
#endif
#if 0 && (1 % ZERO)
error stop 4
#else
r = r + 1
#endif
#if ZERO ? 1 / ZERO : 1
r = r + 1
#else
error stop 5
#endif
#if (-9223372036854775807 - 1) % -1 == 0 && (-9223372036854775807 - 1) / -1 < 0
r = r + 1
#else
error stop 6
#endif
#if 7 / -1 == -7 && 7 % -2 == 1 && -7 / 2 == -3 && -7 % 2 == -1
r = r + 1
#else
error stop 7
#endif
#if 7u % 5 == 2 && -2 / 2u == 9223372036854775807
r = r + 1
#else
error stop 8
#endif
if (r /= 8) error stop 9
print *, r
end program
