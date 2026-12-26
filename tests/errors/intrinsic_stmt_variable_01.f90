! The name of an intrinsic procedure in an INTRINSIC statement is not a
! variable, also with implicit typing.
program intrinsic_stmt_variable_01
intrinsic sin
x = sin
end program
