program format_g_overflow_01
! G editing with an exponent fills the field with asterisks if the number does
! not fit, instead of writing more than w characters.
implicit none
integer, parameter :: dp = kind(1.0d0)
character(20) :: s
write(s, '(G8.3,A)') -1.0e30_dp, '|'
if (s /= '********|') error stop 1
write(s, '(G9.3,A)') -1.0e30_dp, '|'
if (s /= '-.100E+31|') error stop 2
write(s, '(G8.3,A)') 1.0e30_dp, '|'
if (s /= '.100E+31|') error stop 3
write(s, '(G7.3,A)') 1.0e30, '|'
if (s /= '*******|') error stop 4
write(s, '(SP,G8.3,A)') 1.0e30_dp, '|'
if (s /= '********|') error stop 5
write(s, '(2G8.3)') -1.0e30_dp, 1.0e30_dp
if (s /= '********.100E+31') error stop 6
write(s, '(G8.3,A)') -2.5e-300_dp, '|'
if (s /= '********|') error stop 7
print *, "ok"
end program
