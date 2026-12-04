program cpp_err40
! A diagnostic in the operands of #line is reported at them, not at the
! start of the file
#define F(a) a
#line F(1, 2)
end program
