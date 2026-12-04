program cpp_err16
! Tokens after a complete #if expression are an error even if the
! condition is false
#if 0 ! note
#endif
end program
