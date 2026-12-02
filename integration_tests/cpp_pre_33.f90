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
if (r /= 15) error stop 5
print *, r
end program
