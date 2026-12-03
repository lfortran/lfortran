program cpp_pre_41
! An integer constant in #if that starts with 0 is octal; suffixes combine
! with octal and hexadecimal constants
implicit none
integer :: r
r = 0
#if 010 == 8
r = r + 1
#else
error stop 1
#endif
#if 0777 == 511 && 00 == 0 && 0 == 0 && 007 == 7
r = r + 1
#else
error stop 2
#endif
#if 010u == 8 && 010U == 8 && 017L == 15 && 017ll == 15 && 017LL == 15
r = r + 1
#else
error stop 3
#endif
#if 010ul == 8 && 010LU == 8 && 010ULL == 8 && 010llu == 8
r = r + 1
#else
error stop 4
#endif
#if 0x1F == 31 && 0X1f == 31 && 0x1Fu == 31 && 0x1FL == 31 && 0X1fUL == 31
r = r + 1
#else
error stop 5
#endif
#if 0x10ll == 16 && 0x10LLU == 16 && 0xffffffffull > 0
r = r + 1
#else
error stop 6
#endif
#if 010 + 0x10 + 10 == 34 && -010 == -8 && 0100000000000 == 8589934592
r = r + 1
#else
error stop 7
#endif
if (r /= 7) error stop 8
print *, r
end program
