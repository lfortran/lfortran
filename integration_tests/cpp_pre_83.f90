program cpp_pre_83
! #else and #endif followed by a /* */ comment in a file with CRLF line
! endings (this file must keep its CRLF line endings)
implicit none
integer :: r
r = 0
#ifdef NOT_DEFINED
r = r + 100
#else /* c */
r = r + 1
#endif /* c */
#if 1
r = r + 2
#else /* a */ /* b */
r = r + 100
#endif /* a */ /* b */
#if 0
r = r + 100
#else ! note
r = r + 4
#endif /* a
 */
if (__LINE__ /= 23) error stop 1
if (r /= 7) error stop 2
print *, r
end program
