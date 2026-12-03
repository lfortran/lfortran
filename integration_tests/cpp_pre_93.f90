program cpp_pre_93
! A /* */ comment in the parameter list of a function-like #define
! separates the parameters like a blank; it can span lines
implicit none
integer :: r
#define F1(a/**/,b) a+b
#define F2(/**/a,b) a-b
#define F3(a,/**/b) a*b
#define F4(a /* c */ , b /* d */) a+2*b
#define F5(a/* x
 y */,b) 10*a+b
#define F6(/**/) 7
#define F7(	a	,	b	) a-b
#if F1(1,2) != 3
error stop 1
#endif
if (F1(1,2) /= 3) error stop 2
if (F2(5,2) /= 3) error stop 3
if (F3(2,3) /= 6) error stop 4
if (F4(1,2) /= 5) error stop 5
if (F5(1,2) /= 12) error stop 6
if (F6() /= 7) error stop 7
if (F7(5,1) /= 4) error stop 8
if (__LINE__ /= 24) error stop 9
#if 0
#define G(a/**/) a
#endif
#ifdef G
error stop 10
#endif
r = F1(1,2) + F2(5,2) + F3(2,3) + F4(1,2) + F5(1,2) + F6() + F7(5,1)
print *, r
if (r /= 40) error stop 11
end program
