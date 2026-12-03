program cpp_pre_91
! The `#` operator may be separated from its parameter by blanks or tabs
! (C11 6.10.3.2); the argument is stringized as with `#a`
implicit none
character(len=:), allocatable :: s
s = "ok"
#ifndef __GFORTRAN__
! The traditional-mode preprocessor of GFortran does not implement `#`
#define str_blank(a) # a
#define str_blanks(a) #   a
#define str_tab(a) #	a
#define str_second(a, b) a + len(# b)
#define xstr_blank(a) str_blank(a)
#define N 7
if (str_blank(x y) /= "x y") error stop 1
if (str_blanks(x) /= "x") error stop 2
if (str_tab(x y) /= "x y") error stop 3
if (str_blank(  x   y  ) /= "x y") error stop 4
if (str_second(1, abc) /= 4) error stop 5
if (str_blank(N) /= "N") error stop 6
if (xstr_blank(N) /= "7") error stop 7
s = str_blank('q')
if (s /= "'q'") error stop 8
#endif
print *, s
end program
