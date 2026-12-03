program cpp_err30
! A second #else in the same conditional (#19736)
#if 0
#else
#else
#endif
end program
