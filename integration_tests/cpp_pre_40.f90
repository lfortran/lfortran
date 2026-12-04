program cpp_pre_40
! An unsigned operand (U suffix) makes #if arithmetic unsigned (uintmax_t)
! by the usual arithmetic conversions, as in cpp
implicit none
#define UONE 1u
integer :: r
r = 0
#if -1 < 0u
error stop 1
#else
r = r + 1
#endif
#if -1 > 0u && -1 > 0U && -2 > 1ul
r = r + 1
#else
error stop 2
#endif
#if -1u > 0 && ~0u > 0 && (1u - 2) > 0 && (0 - UONE) > 0
r = r + 1
#else
error stop 3
#endif
#if -1 / 2u == 9223372036854775807 && -1 % 3u == 0
r = r + 1
#else
error stop 4
#endif
#if -1u >> 63 == 1 && -1 >> 63 == -1 && 1u << 63 > 0
r = r + 1
#else
error stop 5
#endif
#if (1 ? -1 : 0u) > 0 && (0 ? 0u : -1) > 0 && (0 ? 1u : 1) - 2 > 0
r = r + 1
#else
error stop 6
#endif
#if (-1 < 0u) - 1 < 0 && (0 && 1u) - 1 < 0 && !0u - 2 < 0
r = r + 1
#else
error stop 7
#endif
#if (1u, -1) < 0 && (-1, 1u) - 2 > 0
r = r + 1
#else
error stop 8
#endif
#if 2 << 1u == 4 && 18446744073709551615u == -1 && 0xFFFFFFFFFFFFFFFFu > 0
r = r + 1
#else
error stop 9
#endif
if (r /= 9) error stop 10
print *, r
end program
