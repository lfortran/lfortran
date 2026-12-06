program cpp_err50
! An unterminated comment in an #if expression (#19756)
#if 1 /* x
#endif
end program
