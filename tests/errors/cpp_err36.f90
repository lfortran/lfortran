#define K(a, b) a
#define G(a) K(a)
#define F(a) G
program cpp_err36
! An error in the rescan of a multi-line invocation whose argument list
! follows the replacement of a macro is reported at the whole invocation,
! from the macro name (#17077)
print *, F(1 + &
  2)(3 &
  )
end program
