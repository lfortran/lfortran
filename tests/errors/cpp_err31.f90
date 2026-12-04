program cpp_err31
! #elifndef after #else, diagnosed in a skipped group too (#19736)
#if 0
#ifdef X
#else
#elifndef X
#endif
#endif
end program
