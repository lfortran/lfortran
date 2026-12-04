program cpp_pre_72
! When a /* */ comment continues a --cpp directive past its line, a quote on
! the directive line starts a literal that ends at the matching quote or at
! the end of the line (a backslash-escaped quote does not end it), so a "/*"
! after an unmatched quote is not a comment, and Fortran's "//" is not a
! comment either (as in gfortran's cpp)
implicit none
integer :: r
r = 0
#ifdef UNDEFINED_72 ! isn't /* here
#endif
r = r + 1
! */
#ifndef UNDEFINED_72 ! "x /* here
r = r + 1
#endif
! */
#if 0
#define SKIPPED_72 don't /* here
#endif
r = r + 1
! */
#ifdef UNDEFINED_72 ! sep is '\' /* here
#endif
r = r + 1
! */
#define ESCAPED_72 "a\" /* b"
r = r + 1
! */
#define BACKSLASHES_72 "a\\" /* multi
 line */
if (len(BACKSLASHES_72) /= 3) error stop 6
#define CAT(a,b) a // b /* multi
 line */
if (CAT("x","y") /= "xy") error stop 1
#define STR 'ab' // "c/*" /* multi
 line */
if (STR /= "abc/*") error stop 2
#define QUOTED "a /* b" // 'c */ d'
if (QUOTED /= "a /* bc */ d") error stop 3
if (r /= 5) error stop 4
if (__LINE__ /= 42) error stop 5
print *, r
end program
