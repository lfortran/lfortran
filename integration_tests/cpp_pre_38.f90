program cpp_pre_38
! Macros in #if are replaced textually before the expression is evaluated,
! so the operators of a macro body combine with the surrounding operators
implicit none
#define A 1 + 1
#define B 1 || 1
#define ONE 1
#define NEG -1
#define SUB 3 - NEG
#define F(x) x + 1
#define H(x) x * 2
#define M(x) (x) * 3
#define FST(x, y) x
#define G F
#define HAS_A defined(A)
#define ALIAS UNDEFINED_NAME
#define EMPTY
#define f(a) a*g
#define g(a) f(a)
integer :: r
r = 0
#if A * 0
r = r + 1
#else
error stop 1
#endif
#if A * 0 == 1 && 2 * A == 3
r = r + 1
#else
error stop 2
#endif
#if B && 0
r = r + 1
#else
error stop 3
#endif
#if A != 2
error stop 4
#endif
#if SUB == 4 && 0 - NEG == 1
r = r + 1
#else
error stop 5
#endif
#if F(1) * 0 == 1 && F(ONE) == 2
r = r + 1
#else
error stop 6
#endif
#if H(1 + 1) == 3 && M(1 + 1) == 6
r = r + 1
#else
error stop 7
#endif
#if F(F(1)) == 3 && F(A) == 3 && FST((1, 2), 3) == 2
r = r + 1
#else
error stop 8
#endif
#if G(2) == 3
r = r + 1
#else
error stop 9
#endif
#if HAS_A && !defined(UNDEFINED_NAME)
r = r + 1
#else
error stop 10
#endif
#if defined ALIAS && defined(ALIAS) && !ALIAS
r = r + 1
#else
error stop 11
#endif
#if EMPTY 1 == 1 EMPTY
r = r + 1
#else
error stop 12
#endif
#if F
error stop 13
#endif
#if f(2)(9) == 0
r = r + 1
#else
error stop 14
#endif
#if 0
error stop 15
#elif A * 0
r = r + 1
#else
error stop 16
#endif
#if ONE ? A * 0 : 0
r = r + 1
#else
error stop 17
#endif
if (r /= 14) error stop 18
print *, r
end program
