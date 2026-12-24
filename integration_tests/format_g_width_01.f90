program format_g_width_01
! Gw.d editing of a value that is written as with F editing uses the field
! Fw'.d', w' = w-4 (or w-e-2 for Gw.dEe), followed by blanks. The number has
! to fit in w' columns: the optional zero before the decimal point is left
! out if there is no room for it, and otherwise the field is asterisks.
implicit none
character(20) :: s

! The zero does not fit
write(s, '(g10.4,a)') -0.25d0, "|"
if (s /= "-.2500    |") error stop
write(s, '(g10.4,a)') -0.25, "|"
if (s /= "-.2500    |") error stop
write(s, '(g9.4,a)') 0.25d0, "|"
if (s /= ".2500    |") error stop
write(s, '(sp,g10.4,a)') 0.25d0, "|"
if (s /= "+.2500    |") error stop
write(s, '(g10.4e2,a)') -0.25d0, "|"
if (s /= "-.2500    |") error stop
write(s, '(g11.4e3,a)') -0.25d0, "|"
if (s /= "-.2500     |") error stop
write(s, '(g6.1,a)') 0.3d0, "|"
if (s /= ".3    |") error stop

! The same with real(16)
write(s, '(g10.4,a)') -0.25_16, "|"
if (s /= "-.2500    |") error stop
write(s, '(g9.4,a)') 0.25_16, "|"
if (s /= ".2500    |") error stop

! It does
write(s, '(g11.4,a)') -0.25d0, "|"
if (s /= "-0.2500    |") error stop
write(s, '(g10.4,a)') 0.25d0, "|"
if (s /= "0.2500    |") error stop
write(s, '(g9.4,a)') 0.d0, "|"
if (s /= "0.000    |") error stop
write(s, '(g10.4,a)') -25.d0, "|"
if (s /= "-25.00    |") error stop

! Nothing can be left out
write(s, '(g9.4,a)') -0.25d0, "|"
if (s /= "*********|") error stop
write(s, '(g9.4,a)') -25.d0, "|"
if (s /= "*********|") error stop
write(s, '(g10.4e3,a)') -25.d0, "|"
if (s /= "**********|") error stop
end program
