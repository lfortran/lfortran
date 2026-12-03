program cpp_err20
! An empty operand of ## does not paste the tokens around it together
#define g(a, b) 10 a ## b
#if g(, 1) == 101
#endif
end program
