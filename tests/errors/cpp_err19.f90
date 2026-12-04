program cpp_err19
! A division by zero in an evaluated #if operand is an error
#if 0 && 1 / 0
#elif 1 % (1 - 1)
#endif
end program
