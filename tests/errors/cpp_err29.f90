program cpp_err29
! #elif after #else in the same conditional (#19736)
#if 1
#else
#elif 1
#endif
end program
