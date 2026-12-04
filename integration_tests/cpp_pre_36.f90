program cpp_pre_36
! #if binary operators follow the C precedence ladder (C11 6.5):
! * / %  >  + -  >  << >>  >  < <= > >=  >  == !=  >  &  >  ^  >  |  >  &&  >  ||
implicit none
integer :: r
r = 0
#if (2 | 1 == 1) == 3
r = r + 1
#else
error stop 1
#endif
#if 1 + 1 & 1
error stop 2
#endif
#if (1 == 1 | 2) == 3
r = r + 1
#else
error stop 3
#endif
#if (2 ^ 1 == 1) == 3
r = r + 1
#else
error stop 4
#endif
#if (1 | 2 ^ 3) == 1
r = r + 1
#else
error stop 5
#endif
#if (1 & 2 | 4) == 4
r = r + 1
#else
error stop 6
#endif
#if (1 ^ 3 & 6) == 3
r = r + 1
#else
error stop 7
#endif
#if (4 | 1 & 2) == 4
r = r + 1
#else
error stop 8
#endif
#if (1 << 2 + 1) == 8
r = r + 1
#else
error stop 9
#endif
#if (16 >> 1 + 1) == 4
r = r + 1
#else
error stop 10
#endif
#if (1 << 1 * 3) == 8
r = r + 1
#else
error stop 11
#endif
#if (1 == 2 < 3)
r = r + 1
#else
error stop 12
#endif
#if (0 < 1 == 1)
r = r + 1
#else
error stop 13
#endif
#if 1 || 0 && 0
r = r + 1
#else
error stop 14
#endif
#if 1 || 1 && 0
r = r + 1
#else
error stop 15
#endif
#if (2 * 3 % 4) == 2
r = r + 1
#else
error stop 16
#endif
#if (5 - 3 - 1) == 1 && (8 / 4 / 2) == 1
r = r + 1
#else
error stop 17
#endif
#if 10 - 2 * 3 == 4 && 1 | 0
r = r + 1
#else
error stop 18
#endif
#if 1 < 2 << 3
r = r + 1
#else
error stop 19
#endif
#if (3 > 2 != 0) == 1
r = r + 1
#else
error stop 20
#endif
#if 1 + 1 & 1 | 0
error stop 21
#endif
#if (3 > 2 > 1) == 0 && 1 < 2 < 3
r = r + 1
#else
error stop 23
#endif
if (r /= 20) error stop 22
print *, r
end program
