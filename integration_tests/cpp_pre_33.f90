program cpp_pre_33
! Unary '!' in #if is an operand of any binary operator and yields 0 or 1
implicit none
#define X 1
#define Z 0
#define M !0
integer :: r
r = 0
#if 1 & !0
r = r + 1
#endif
#if 2 & !0
error stop 1
#endif
#if (1 > 0) & !defined(Y)
r = r + 1
#endif
#if defined(X) & !defined(Y)
r = r + 1
#endif
#if defined (X) & (X > 0) & !defined(Y)
r = r + 1
#endif
#if 1 & !defined(X)
error stop 2
#endif
#if X & !Z
r = r + 1
#endif
#if 1 | !0
r = r + 1
#endif
#if 1 ^ !0
error stop 3
#endif
#if 1 + !0 == 2
r = r + 1
#endif
#if 1 == !0
r = r + 1
#endif
#if -!0 == -1
r = r + 1
#endif
#if 1 & !!1
r = r + 1
#endif
#if 1 & !(2 > 1)
error stop 4
#endif
#if 3 * !0 == 3
r = r + 1
#endif
#if !1 & 0
error stop 6
#endif
#if !-1
error stop 7
#endif
#if defined(X) & 2
error stop 8
#endif
#if 1 & defined(X)
r = r + 1
#endif
#if defined(X) == 1
r = r + 1
#endif
#if !!5 == 1
r = r + 1
#endif
#if M
r = r + 1
#endif
#if X & !M
error stop 9
#endif
! A macro used in #if is evaluated as a whole expression
#define BOTH defined(X) && defined(NOPE)
#define EITHER defined(NOPE) || defined(X)
#define NONE !defined(NOPE) && defined(NOPE2)
#define ONLY_X !defined(NOPE) && defined(X)
#define ONE_EQ_TWO 1 == 2
#define ZERO_OR_ONE 0 || 1
#define LESS(a, b) a < b
#if BOTH
error stop 10
#endif
#if EITHER
r = r + 1
#endif
#if NONE
error stop 11
#endif
#if ONLY_X
r = r + 1
#endif
#if ONE_EQ_TWO
error stop 12
#endif
#if ZERO_OR_ONE
r = r + 1
#endif
#if LESS(1, 2)
r = r + 1
#endif
#if LESS(2, 1)
error stop 13
#endif
! C integer suffixes are accepted in #if
#define LV 1L
#define UV 1u
#define ULV 1UL
#define ULLV 10ULL
#define HV 0x10UL
#if LV
r = r + 1
#endif
#if UV
r = r + 1
#endif
#if ULV == 1
r = r + 1
#endif
#if LV == 1UL
r = r + 1
#endif
#if ULLV == 10
r = r + 1
#endif
#if HV == 16
r = r + 1
#endif
#if 0L
error stop 14
#endif
#if 1L == 1
r = r + 1
#endif
#if 0x10UL == 16
r = r + 1
#endif
if (r /= 27) error stop 5
print *, r
end program
