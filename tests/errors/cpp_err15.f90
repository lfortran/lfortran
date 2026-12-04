program cpp_err15
! Tokens after a complete #if expression are an error, but not in a group
! that is skipped or after a branch that was taken
#if 0
#if 1 skipped
#endif
#elif 1
#elif 1 not evaluated
#endif
#if 1 print *, "leaked"
#endif
end program
