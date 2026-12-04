program cpp_pre_82
! Any text after #else and #endif is ignored: several /* */ comments, a
! comment followed by more text, a Fortran ! comment, other tokens. A /* */
! comment that continues on the following lines belongs to the directive.
implicit none
integer :: r
r = 0
#if 0
r = r + 100
#else ! note
r = r + 1
#endif
#if 0
r = r + 100
#else /* a */ /* b */
r = r + 2
#endif /* a */ /* b */
#ifdef NOT_DEFINED
r = r + 100
#else/* a */ junk
r = r + 4
#endif/* a */ junk
#if 1
r = r + 8
#else junk
r = r + 100
#endif NOT_DEFINED
#if 0
r = r + 100
#else /* a
#endif
r = r + 200
 */
r = r + 16
#endif /* a
#else
r = r + 300
 */ junk
#if 0
#if 1
r = r + 100
#else /* a */ /* b */ ! c
r = r + 200
#endif /* a */ /* b */
r = r + 400
#else ! c
r = r + 32
#endif ! c
if (__LINE__ /= 49) error stop 1
if (r /= 63) error stop 2
print *, r
end program
