program cpp_pre_71
! A /* */ comment that starts on a #define, #ifdef, #ifndef, #include, #if
! or #elif line can continue on the following lines: the directive ends with
! the line that ends the comment, also when the directive is skipped
implicit none
integer :: r
r = 0
#define OBJ 1 /* a
 */ + 1
#define FN(x) x /* a
 b */ * 2
#define DOC 5 /** doc
 **/
if (OBJ /= 2) error stop 1
if (FN(3) /= 6) error stop 2
if (DOC /= 5) error stop 3
#if OBJ == 2 && FN(3) == 6 && DOC == 5
r = r + 1
#else
error stop 4
#endif
#ifdef OBJ /* a
   b */
r = r + 1
#endif
#ifndef OBJ /** a
   b **/
error stop 5
#endif
if (__LINE__ /= 30) error stop 6
#include "cpp_pre_71_include.h" /* a
   b */
if (INC_VAL /= 4) error stop 7
#if 0
#define OBJ 7 /* a
#endif */
#ifdef OBJ /* a
#endif */
#if 1 /* a
#endif */
#elif 1 /* a
#endif */
#endif
#endif
error stop 8
#endif
#if 1
r = r + 1
#elif 1 /* a
#endif
#else */
error stop 9
#endif
if (OBJ /= 2) error stop 10
if (r /= 3) error stop 11
print *, r
end program
