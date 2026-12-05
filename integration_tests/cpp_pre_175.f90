program cpp_pre_175
! A computed #include: an operand that is not "file" or <file> is
! macro-expanded, and the result must be "file" or <file>
implicit none
integer :: r
r = 0
#define Q1 "q1.h"
#include Q1
! A macro that expands to another macro
#define Q2 Q3
#define Q3 "q2.h"
#include Q2
! Function-like macros
#define ID(x) x
#include ID("q3.h")
#define ANGLE(x) <x.h>
#define Q4 ANGLE(q4)
#include Q4
! Skipped: neither expanded nor checked
#if 0
#include Q1
#include
#include q1.h
#endif
! The result of a macro expansion is not a directive
#define Q5 "cpp_pre_175_nonexistent.h"
#define D_INCLUDE #include Q5 /*
*/
D_INCLUDE
if (r /= 1111) error stop 1
print *, r
end program
