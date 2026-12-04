program cpp_pre_110
! __LINE__ in #if and #elif expressions is the current line number
implicit none
integer :: r
r = 0
#if __LINE__ > 0
r = r + 1
#else
error stop 1
#endif
#if __LINE__ == 11
r = r + 1
#else
error stop 2
#endif
#if 0
error stop 3
#elif __LINE__ == 18
r = r + 1
#else
error stop 4
#endif
#define L __LINE__
#if L == 24
r = r + 1
#else
error stop 5
#endif
#define F(x) x
#if F(__LINE__) == 30
r = r + 1
#else
error stop 6
#endif
#if __LINE__ == 35 && \
    __LINE__ == 36
r = r + 1
#else
error stop 7
#endif
#line 100
#if __LINE__ == 100
r = r + 1
#else
error stop 8
#endif
#if __LINE__ == 105
r = r + 1
#else
error stop 9
#endif
if (r /= 8) error stop 10
print *, r
end program
