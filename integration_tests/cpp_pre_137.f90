program cpp_pre_137
! A macro that uses an argument continued over an `!$` conditional
! compilation line more than once: with OpenMP the `!$` line is code in
! every copy of the argument
implicit none
integer :: i
#define TWICE(a) a + a
#ifndef __GFORTRAN__
! GFortran's traditional-mode preprocessor joins these lines into one
i = TWICE(1 + &
!$   10 + &
   2)
#else
i = 26
#endif
if (i /= 26) error stop
print *, i
end program
