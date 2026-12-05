! A form feed or a vertical tab (written as 0x0C and 0x0B bytes in this
! file) between the name of a function-like macro and its `(` is white
! space, so the macro is still invoked (#19852)
program cpp_pre_180
implicit none
#define F(a) a
#define G(a, b) a + b
#define NAME F
if (F(1) /= 1) error stop 1
if (F(2) /= 2) error stop 2
if (G  (3, 4) /= 7) error stop 3
if (NAME(5) /= 5) error stop 4
if (NAME(6) /= 6) error stop 5
print *, F(7), F(8)
end program
