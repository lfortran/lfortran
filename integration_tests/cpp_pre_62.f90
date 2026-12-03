program cpp_pre_62
! The operands of `##` are pasted without the blanks around the arguments
! and without being macro-replaced first, an empty operand is a placemarker,
! and the pasted name is replaced when rescanned (C11 6.10.3.1, 6.10.3.3)
implicit none
integer :: x1, N1, A1, xz, P1
character(len=:), allocatable :: s
x1 = 1
N1 = 2
A1 = 4
xz = 5
P1 = 6
#ifndef __GFORTRAN__
! The traditional-mode preprocessor of GFortran does not implement `##`
#define cat(a, b) a ## b
#define xcat(a, b) cat(a, b)
#define three(a, b, c) a ## b ## c
#define str(s) #s
#define xstr(s) str(s)
#define g5(a, b) xstr(10 a ## b)
#define N 7
#define A A
#define B B
#define AB 77
#define P1 P1 + 1
#define OBJ x ## 1
#define glue(a, b) a ## b
#define xglue(a, b) glue(a, b)
#define HIGHLOW 3
#define LOW LOW + 4
#define HELLO "hello"
if (cat(x, 1) /= 1) error stop 1
if (cat(N, 1) /= 2) error stop 2
if (cat(A, 1) /= 4) error stop 3
if (xcat(A, B) /= 77) error stop 4
if (three(x, , z) /= 5) error stop 5
if (three(, x, 1) /= 1) error stop 6
if (g5(,1) /= "10 1") error stop 7
if (g5(1,) /= "10 1") error stop 8
if (xcat(P1, ) /= 7) error stop 9
if (OBJ /= 1) error stop 10
if (glue(HIGH, LOW) /= 3) error stop 11
if (xglue(HIGH, LOW) /= 7) error stop 12
s = cat(HEL, LO)
if (s /= "hello") error stop 13
#endif
print *, "ok"
end program
