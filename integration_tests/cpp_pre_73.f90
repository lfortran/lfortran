program cpp_pre_73
! A /* */ comment continues a --cpp #warning, #error or #line directive past
! its line, also in a skipped group, so a "#endif" in the comment is not a
! directive (as in gfortran's cpp)
implicit none
integer :: r
r = 0
#warning cpp_pre_73 /* multi
r = r + 100
 line */
r = r + 1
#if 0
#error /* x
#endif
*/
#endif
r = r + 1
#ifdef UNDEFINED_73
#warning it is /* x
#endif
*/
#endif
r = r + 1
#if 0
#line 5 /* x
#endif
*/
#endif
r = r + 1
if (r /= 4) error stop 1
if (__LINE__ /= 31) error stop 2
print *, r
end program
