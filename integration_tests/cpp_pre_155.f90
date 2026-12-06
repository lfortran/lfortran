! A form feed (written as a 0x0C byte in this file) separates the parts of
! a preprocessor directive like a blank: after `#`, around the directive
! name, the macro name, the parameters and the body, and between the tokens
! of #if and #elif expressions (#19830)
program cpp_pre_155
implicit none
integer :: k
#define ONE 1
#defineTWO 2
#define THREE3
#define FOUR 4
#define ADD(a,b)a + b
#define ID(a)a
k = 0
if (ONE /= 1) error stop 1
if (TWO /= 2) error stop 2
if (THREE /= 3) error stop 3
if (FOUR /= 4) error stop 4
if (ADD(1, 2) /= 3) error stop 5
if (ID(6) /= 6) error stop 6
#undefONE
#ifdef ONE
error stop 7
#endif
#undef TWO
#ifdef TWO
error stop 8
#endif
#ifdefTHREE
k = k + 1
#else
error stop 9
#endif
#ifndefNOPE
k = k + 1
#else
error stop 10
#endif
#ifdef THREE
k = k + 1
#else
error stop 11
#endif
#if 0
error stop 12
#elif 1
k = k + 1
#else
error stop 13
#endif
#if1+1==2
k = k + 1
#else
error stop 14
#endif
#if THREE>2
k = k + 1
#else
error stop 15
#endif
#if defined(THREE) && defined(THREE) && definedTHREE && !defined(NOPE)
k = k + 1
#else
error stop 16
#endif
#if 0
error stop 17
#elif1
k = k + 1
#else
error stop 18
#endif
#include"cpp_pre_71_include.h"
if (INC_VAL /= 4) error stop 19
#undef INC_VAL
#include "cpp_pre_71_include.h"
if (INC_VAL /= 4) error stop 20
! Trailing blanks are not part of a replacement list, which shows when it
! ends inside a character literal that the use closes
#define S 'ab   
if (len(S') /= 2) error stop 22
if (k /= 8) error stop 21
print *, k
end program
