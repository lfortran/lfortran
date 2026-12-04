program preprocessor26
! An integer constant in #if that does not fit in intmax_t but fits in
! uintmax_t is unsigned, as in ISO cpp (gfortran -cpp, a traditional
! preprocessor, keeps it signed and takes the #else branches)
implicit none
#if 18446744073709551615 > 0
print *, 1
#else
print *, -1
#endif
#if 9223372036854775808 > 0 && 0x8000000000000000 > 0
print *, 2
#else
print *, -2
#endif
#if 0xFFFFFFFFFFFFFFFF > 0 && 0o1777777777777777777777 > 0 && 0b1111111111111111111111111111111111111111111111111111111111111111 > 0
print *, 3
#else
print *, -3
#endif
#if 9223372036854775807 > 0 && -9223372036854775807 < 0 && 18446744073709551615 == -1
print *, 4
#else
print *, -4
#endif
end program
