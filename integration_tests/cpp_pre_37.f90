program cpp_pre_37
! #if supports the conditional operator ?:, unary ~ and the comma operator
implicit none
#define X 1
#define MASK ~0
#define SEL(c) ((c) ? 10 : 20)
integer :: r
r = 0
#if (1 ? 2 : 3) == 2
r = r + 1
#else
error stop 1
#endif
#if 0 ? 0 : 1
r = r + 1
#else
error stop 2
#endif
#if 1 ? 0 : 1
error stop 3
#endif
#if ~0 == -1
r = r + 1
#else
error stop 4
#endif
#if (1,2) == 2
r = r + 1
#else
error stop 5
#endif
#if 0 ? 1 : 0 ? 0 : 5
r = r + 1
#else
error stop 6
#endif
#if 1 ? 0 : 1 ? 1 : 1
error stop 7
#endif
#if 0 || 0 ? 0 : 1
r = r + 1
#else
error stop 8
#endif
#if (1 ? 2, 3 : 0) == 3
r = r + 1
#else
error stop 9
#endif
#if 0 ? 1 / 0 : 1
r = r + 1
#else
error stop 10
#endif
#if 1 ? 1 : 1 % 0
r = r + 1
#else
error stop 11
#endif
#if ~~5 == 5 && -~0 == 1 && (~5 & 7) == 2 && !~-1
r = r + 1
#else
error stop 12
#endif
#if (1 ? 2 : 3) + 1 == 3
r = r + 1
#else
error stop 13
#endif
#if (0, 1) && (1, 0)
error stop 14
#endif
#if SEL(0) == 20 && SEL(X) == 10
r = r + 1
#else
error stop 15
#endif
#if MASK == -1
r = r + 1
#else
error stop 16
#endif
#if 0
error stop 17
#elif 0 ? 0 : 1
r = r + 1
#else
error stop 18
#endif
#if 0, 1
r = r + 1
#else
error stop 19
#endif
#if 1, 0
error stop 20
#endif
#if ((1 ? 0 : 1) ? 5 : 6) == 6
r = r + 1
#else
error stop 21
#endif
#if defined(X) ? X + 1 == 2 : 0
r = r + 1
#else
error stop 22
#endif
#if (2 > 1 ? 7 : 8) == 7
r = r + 1
#else
error stop 23
#endif
if (r /= 18) error stop 24
print *, r
end program
