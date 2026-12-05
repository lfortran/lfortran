! Text from a macro expansion that looks like a function-like #define is not
! a directive, as in cpp, even if a comment in it spans lines (#19809)
#define D #define G(a) 2
#define E #define H(a /*
*/) 3
program cpp_pre_131
implicit none
integer :: G(1), H(1)
G = 5
H = 6
D
E
if (G(1) /= 5) error stop
if (H(1) /= 6) error stop
print *, G(1), H(1)
end program
