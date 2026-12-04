program cpp_err55
! The location of a token from a macro expansion covers the macro
! invocation, also for a one-character expansion in the middle, at the start
! and at the end of a line, and for the last token of an expansion (#19772)
#define YY z
#define FF(x) x
#define XY y + z
implicit none
integer :: y
print *, YY
YY = 1
y = y + YY
print *, FF(z)
print *, XY
end program
