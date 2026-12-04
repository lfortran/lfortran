program cpp_pre_81
! A /* */ comment in the text of a skipped group is skipped as a whole, so a
! directive on a line inside it does not end or change the group
implicit none
integer :: r
r = 0
#if 0
/*
#endif
*/
r = r + 100
#endif
#ifdef NOT_DEFINED
r = r + 200 /* a
#else
#endif
 */ r = r + 300
#else
r = r + 1
#endif
#if 0
a /* b
#elif 1
*/ r = r + 500
r = r + 400
#else
r = r + 2
#endif
#if 0
print *, '/*'
#else
r = r + 4
#endif
if (__LINE__ /= 34) error stop 1
if (r /= 7) error stop 2
print *, r
end program
