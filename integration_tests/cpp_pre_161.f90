! A function-like #define in a skipped group is skipped as a whole: a quote
! in its body does not start a character literal that hides a comment
program cpp_pre_161
implicit none
integer :: k, m
k = 1
m = 1
#if 0
#define F(a) 'abc
/*
#endif
*/
k = 2
#endif
#ifdef NOTDEF
#define G(a) 'a' // "b
/* x
#else
*/
m = 2
#endif
print *, k, m
if (k /= 1) error stop 1
if (m /= 1) error stop 2
end program
