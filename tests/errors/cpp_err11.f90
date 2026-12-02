program cpp_err11
! A macro used in #if must expand to a complete expression; the error in
! the nested macro INNER is reported at OUTER in the directive
implicit none
#define INNER real(8)
#define OUTER 1 + INNER
#if 0 || OUTER
print *, "OUTER"
#endif
end program
