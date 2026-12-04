program cpp_pre_130
! Function-like macros defined with -D on the command line
implicit none
integer :: x
x = 4
if (PLUS1(5) /= 6) error stop
if (MUL(2, 3) /= 6) error stop
if (SUB(7, 2) /= 5) error stop
if (ANSWER() /= 42) error stop
if (ONE(x) /= 1) error stop
if (TWICE(x) /= 8) error stop
if (OBJ /= 3) error stop
if (OBJ2 /= 4) error stop
if (OBJ3 /= 5) error stop
print *, PLUS1(5), MUL(2, 3), SUB(7, 2), ANSWER(), ONE(x), TWICE(x), OBJ, &
    OBJ2, OBJ3
end program
