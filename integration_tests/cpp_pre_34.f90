program cpp_pre_34
! Function-like macros called with empty arguments (issue #19644)
implicit none
#define ID(x) x
#define D(a,b) a b
#define Z() 3
#define __IDENTITY(x) x
#define __T_DECLARE__(type,kindlen) __IDENTITY(type)__IDENTITY(kindlen)
#define __T_type__ logical
#define __T_kindlen_component__
#define __T_declare_component__ __T_DECLARE__(__T_type__,__T_kindlen_component__)
__T_declare_component__ :: item
integer :: i, j, k, l, m
i = 2 ID()
j = D(4,)
k = D(,5)
l = 6 ID( )
m = Z()
item = .true.
if (i /= 2) error stop 1
if (j /= 4) error stop 2
if (k /= 5) error stop 3
if (l /= 6) error stop 4
if (m /= 3) error stop 5
if (.not. item) error stop 6
#if D(,1)
i = i + 1
#endif
#if Z() == 3
i = i + 1
#endif
if (i /= 4) error stop 7
print *, i, j, k, l, m, item
end program
