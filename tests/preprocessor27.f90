program preprocessor27
! A macro is not replaced again while its own replacement is rescanned
! (C11 6.10.3.4p2): a self-referential macro in the text of the program
! is left as an identifier, as in ISO cpp. Fortran names are not case
! sensitive, so `h` and `k` are the names H and K produce.
implicit none
#define A A
#define B C
#define C B
#define F(x) F(x)
#define H H + 1
#define G(x) x + 1
#define S(x) x
#define T S(T)
#define K(x) x(2)
integer :: A, B, C, T, h
A = 1
B = 2
C = 3
T = 5
h = 10
print *, A, B, C, T
print *, F(1)
print *, H
print *, G(H)
print *, S(A)
print *, K(K)
contains
integer function F(x)
integer, intent(in) :: x
F = x + 41
end function
integer function k(x)
integer, intent(in) :: x
k = x + 100
end function
end program
