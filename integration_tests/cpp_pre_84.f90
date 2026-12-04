program cpp_pre_84
! A /* */ comment directly after the macro name of an object-like #define
! separates the name from the body like a blank; it can span lines, and
! a ( after it starts the body, not a parameter list
implicit none
integer :: r, k
r = 0
k = 10
#define A/**/2
#define B/* c */ 3
#define C/**/
#define D/* a
 b */5
#define E/**/(k) + 1
#define F(a)/**/a+1
#ifndef A
error stop 1
#endif
#ifndef C
error stop 2
#endif
#if A != 2
error stop 3
#endif
if (A /= 2) error stop 4
if (B /= 3) error stop 5
r = r + 4 C
if (r /= 4) error stop 6
if (D /= 5) error stop 7
if (E /= 11) error stop 8
if (F(2) /= 3) error stop 9
if (__LINE__ /= 32) error stop 10
#if 0
#define G/* a
#endif
 */
#endif
#ifdef G
error stop 11
#endif
r = r + A + B + D + E + F(2)
if (r /= 28) error stop 12
print *, r
end program
