program cpp_pre_94
! A directive name ends where an identifier ends: #iffy, #ifdefX and #elif1
! are not #if, #ifdef and #elif, so in a skipped group they are ignored and
! neither open nor switch a group
implicit none
integer :: r
r = 0
#if 0
#iffy
#ifdefX
#if_x
#ifndefY
#elif1
error stop 1
#warnings x
#errorx y
#endif
#if 0
#elif1
error stop 2
#else
r = r + 1
#endif
! An #ifdef or #ifndef without a name in a skipped group still opens a group
#if 0
#ifdef
#endif
error stop 3
#endif
#if 0
#ifndef/**/
#else
error stop 4
#endif
#endif
! A character that cannot continue a name ends the directive name
#if(1)
r = r + 10
#endif
#if!0
r = r + 100
#endif
#if 0
#elif(1)
r = r + 1000
#endif
#if-1
r = r + 10000
#endif
print *, r
if (r /= 11111) error stop 5
end program
