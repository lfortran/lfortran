program cpp_err17
! An integer constant in #if that does not fit in uintmax_t (64 bits)
#if 99999999999999999999 > 0
#endif
end program
