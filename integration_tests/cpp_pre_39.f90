program cpp_pre_39
! #if evaluates in the widest signed integer type (intmax_t, 64 bits), so
! values above 32 bits are neither truncated nor rejected, and overflow wraps
implicit none
#define BIG 10000000000
integer :: r
r = 0
#if 2147483647 + 1 > 0
r = r + 1
#else
error stop 1
#endif
#if 4294967296 > 0
r = r + 1
#else
error stop 2
#endif
#if 2147483647 * 2 == 4294967294
r = r + 1
#else
error stop 3
#endif
#if 0x100000000 == 4294967296 && 0x7FFFFFFFFFFFFFFF == 9223372036854775807
r = r + 1
#else
error stop 4
#endif
#if (1 << 40) == 1099511627776 && 4294967296 >> 32 == 1
r = r + 1
#else
error stop 5
#endif
#if -2147483648 - 1 == -2147483649 && -9223372036854775807 - 1 < 0
r = r + 1
#else
error stop 6
#endif
#if BIG / 10 == 1000000000 && BIG % 3 == 1
r = r + 1
#else
error stop 7
#endif
#if 9223372036854775807 + 1 < 0
r = r + 1
#else
error stop 8
#endif
#if -1 >> 70 == -1 && 4 << -1 == 2 && 4 >> -1 == 8 && 1 >> 64 == 0
r = r + 1
#else
error stop 9
#endif
#if 0x1Fu == 31 && 4294967296LL == 4294967296
r = r + 1
#else
error stop 10
#endif
if (r /= 10) error stop 11
print *, r
end program
