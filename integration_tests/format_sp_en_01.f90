program format_sp_en_01
! SP adds no sign to a negative number, also if the number fills the field in
! EN editing. The field was empty, and the rest of the record moved left.
implicit none
integer, parameter :: dp = kind(1.0d0), qp = selected_real_kind(33)
character(20) :: s
write(s, '(SP,EN9.1,A)') -2.5e-30_dp, '|'
if (s /= ' -2.5E-30|') error stop 1
write(s, '(SP,EN8.1,A)') -2.5e-30_dp, '|'
if (s /= '-2.5E-30|') error stop 2
write(s, '(SP,EN8.1,A)') -2.5e-300_dp, '|'
if (s /= '-2.5-300|') error stop 3
write(s, '(SP,EN8.1,A)') 2.5e-30_dp, '|'
if (s /= '+2.5E-30|') error stop 4
write(s, '(SP,EN7.1,A)') 2.5e-30_dp, '|'
if (s /= '*******|') error stop 5
write(s, '(SP,EN8.1,A)') -2.5, '|'
if (s /= '-2.5E+00|') error stop 6
write(s, '(SP,EN12.3,A)') -1.0e200_qp, '|'
if (s /= '-100.000+198|') error stop 7
write(s, '(SP,2EN8.1)') -2.5e-30_dp, 2.5e-30_dp
if (s /= '-2.5E-30+2.5E-30') error stop 8
print *, "ok"
end program
