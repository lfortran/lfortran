program cpp_pre_88
! Files read by #include that start with a UTF-8 byte order mark (EF BB BF):
! the mark is not part of the included text, a directive on the first line
! of such a file is processed, and its lines are counted from the first one
implicit none
#include "cpp_pre_88_include.h"
#include "cpp_pre_88_define.h"
integer, parameter :: m = CPP_PRE_88_M
print *, k, l, m
if (k /= 5) error stop
if (l /= 2) error stop
if (m /= 7) error stop
end program
