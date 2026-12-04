program cpp_pre_80
! Text after the macro name of an #undef (comments, extra tokens) is ignored
! and the macro is still undefined; a /* */ comment can continue on the
! following lines, which the #undef then includes
implicit none
integer :: r
r = 0
#define A 1
#define B 2
#define C 3
#define D 4
#define E 5
#define AB 6
#undef A /* c */
#undef B // c
#undef C/**/
#undef D /* a */ /* b */
#undef E /* a
#define E 7
 */
#undef AB/* c */
#ifdef A
error stop 1
#endif
#ifdef B
error stop 2
#endif
#ifdef C
error stop 3
#endif
#ifdef D
error stop 4
#endif
#ifdef E
error stop 5
#endif
#ifdef AB
error stop 6
#endif
if (__LINE__ /= 40) error stop 7
#define F 8
#if 0
#undef F /* a
#endif
 */
#endif
#ifndef F
error stop 8
#endif
#ifdef F
r = r + F
#endif
if (r /= 8) error stop 9
print *, r
end program
