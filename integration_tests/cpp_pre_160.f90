! The result of a macro expansion is never a directive, also when its only
! newline is inside a comment that continues on the following line
#define X 7
#define D_DEFINE #define G 2 /*
*/
#define D_UNDEF #undef X /*
*/
#define D_IFDEF #ifdef X /*
*/
#define D_IFNDEF #ifndef X /*
*/
#define D_IF #if 0 /*
*/
#define D_ELSE #else /*
*/
#define D_ENDIF #endif /*
*/
#define D_ERROR #error bad /*
*/
#define D_ELIF #elif 1 /*
*/
#define D_ELIFDEF #elifdef X /*
*/
#define D_WARNING #warning bad /*
*/
#define D_INCLUDE #include "cpp_pre_160_nonexistent.h" /*
*/
#define D_FN(a) #undef a /*
*/
program cpp_pre_160
implicit none
integer :: G, k, m
G = 5
k = 3
D_DEFINE
D_UNDEF
D_IFDEF
D_IFNDEF
D_IF
k = 4
#if 1
D_ELSE
k = k + 1
D_ENDIF
k = k + 1
#endif
D_ERROR
m = 1
#if 1
D_ELIF
m = m + 1
D_ELIFDEF
m = m + 1
#endif
D_WARNING
D_INCLUDE
D_FN(X)
print *, G, X, k, m
if (G /= 5) error stop 1
if (X /= 7) error stop 2
if (k /= 6) error stop 3
if (m /= 3) error stop 5
#ifndef X
error stop 4
#endif
end program
