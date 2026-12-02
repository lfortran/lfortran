program cpp_pre_32
! Quoted #include inside an included file is searched relative to the
! directory of the including file first: cpp_pre_32_shadow.inc exists both
! next to this file (shadow_val = 1) and in cpp_pre_32_include/
! (shadow_val = 5), and the nested include must find the latter
implicit none
#include "cpp_pre_32_include/a.inc"
if (b_val /= 42) error stop 1
if (c_val /= 7) error stop 2
if (d_val /= 3) error stop 3
if (shadow_val /= 5) error stop 4
print *, b_val, c_val, d_val, shadow_val
end program
