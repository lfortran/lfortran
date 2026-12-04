program cpp_err28
! The name in an evaluated #elifndef must be an identifier (#19734)
#if 0
#elifndef(X)
#endif
end program
