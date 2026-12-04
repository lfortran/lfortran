program line_directive_03
! A runtime error is reported at the logical file and line set by a line
! directive, with the code that was compiled (#581)
implicit none
integer :: x(3), i
i = 4
#line 100 "virtual.f90"
x(i) = 1
print *, x(1)
end program
