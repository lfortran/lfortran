#define G(a, b) a
#define F(a) G(a)
program cpp_err35
! An error in the rescanned replacement of a macro is reported at the
! invocation (#17077)
print *, F(1)
end program
