program line_directive_04
! A runtime error after a line directive is reported at its logical line, but
! shows the code that was compiled, not the text at that line (#581)
implicit none
integer :: x(3), i
i = 4
#line 1
x(i) = 1
print *, x(1)
end program
