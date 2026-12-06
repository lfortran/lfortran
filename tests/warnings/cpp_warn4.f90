#define F(a) a
program cpp_warn4
! A #warning in a multi-line macro argument is reported at the invocation
! (#17077)
implicit none
print *, F(1
#warning in the argument
)
end program
