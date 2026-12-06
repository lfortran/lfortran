program cpp_err56
! The runtime error span of an expression from macro expansions covers the
! macro invocations: it starts at a long macro name that expands to a
! one-character name and ends at the end of a macro whose expansion ends
! after the expression (#19772)
#define LONGNAME a
#define IDX (i) + 1
implicit none
integer :: a(3), i
i = 5
a = 1
print *, LONGNAME IDX
end program
