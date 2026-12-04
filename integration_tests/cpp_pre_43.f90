program cpp_pre_43
! A /* */ comment on an #if or #elif line can continue on the following
! lines: the directive ends with the line that ends the comment
implicit none
integer :: r
r = 0
#if 0 /* first line
   second line */ || 1
r = r + 1
#else
error stop 1
#endif
#if 0
error stop 2
#elif 1 /* a
 b */ && 0
error stop 3
#else
r = r + 1
#endif
#if 2 /* a
 b
 c */ == 2 /* d */
r = r + 1
#else
error stop 4
#endif
#if 1 /* only a
 comment */
r = r + 1
#endif
if (r /= 4) error stop 5
print *, r
end program
