program cpp_pre_70
! A C comment ends at the first star-slash, even when more stars precede it
implicit none
#define C_VAL 3 /** c **/
integer :: r
r = 0
#if 1 /** doc **/
r = r + 1
#else
error stop 1
#endif
#if 0
error stop 2
#elif 1 /** doc **/
r = r + 1
#else
error stop 3
#endif
#if 0 /* x **/
error stop 4
#else
r = r + 1
#endif
#if 1 /***/
r = r + 1
#else
error stop 5
#endif
#if C_VAL == 3
r = r + 1
#else
error stop 6
#endif
r = r + C_VAL
r = r + 1 /** doc **/
#if 0 /** doc **/
error stop 7
#endif
#if 1 /* c */
r = r + 1
#endif
print *, r
if (r /= 10) error stop 8
end program
