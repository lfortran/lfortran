program cpp_pre_95
! #elifdef NAME and #elifndef NAME (C23) select a group like
! #elif defined(NAME) and #elif !defined(NAME)
implicit none
integer :: r
r = 0
#define X
#define F(a) a
#undef Z
#if 0
error stop 1
#elifdef X
r = r + 1
#else
error stop 2
#endif
#if 0
error stop 3
#elifdef Y
error stop 4
#elifndef Y
r = r + 10
#elifndef Z
error stop 5
#else
error stop 6
#endif
#if 0
#elifndef X
error stop 7
#elifdef F
r = r + 100
#endif
! After a taken group, #elifdef and #elifndef are not evaluated
#if 1
r = r + 1000
#elifdef X
error stop 8
#elifndef Y
error stop 9
#elifdef
error stop 10
#elifndef 1
error stop 11
#else
error stop 12
#endif
! Chains mixing #elif, #elifdef and #elifndef
#ifdef Y
error stop 13
#elif defined(Y)
error stop 14
#elifndef X
error stop 15
#elif 0
error stop 16
#elifdef Z
error stop 17
#elif defined(X) && !defined(Y)
r = r + 10000
#elifdef X
error stop 18
#endif
! In a skipped group they only keep the nesting
#if 0
#if 1
#elifdef X
#elifndef Y
#elifdef
#elifndef(X)
#else
#endif
error stop 19
#elifdef X
r = r + 100000
#endif
! Comments and blanks around the name
#if 0
#elifdef/**/Y
error stop 20
# /* c */ elifndef /* c */ Y /* c */
r = r + 1000000
#endif
! A name that continues the directive name is not #elifdef or #elifndef
#if 0
#elifdefX
error stop 21
#elifndefY
error stop 22
#endif
print *, r
if (r /= 1111111) error stop 23
end program
