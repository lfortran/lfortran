program cpp_err12
! An incomplete macro body used in #if is an error reported at the macro
implicit none
#define BAD +
#if BAD
print *, "BAD"
#endif
end program
