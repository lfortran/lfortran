program format_129
! F editing rounds the exact binary value, not the product decimal_part * 10^d
! after that product has itself been rounded to a tie. 0.015d0 is the binary
! number 0.014999999999999999445, so 0.015d0 * 100 is the tie 1.5 in double
! and only the error of that product tells that the value is below it.
implicit none
character(len=32) :: s
real(8) :: x(4) = [0.015d0, 0.045d0, 0.075d0, 0.105d0]
real(4) :: y = 0.015_4

! Below the half-way point: the tie must not be rounded away from zero
write(s, "(4f6.2)") x
print "(a)", trim(s)
if (s /= "  0.01  0.04  0.07  0.10") error stop
write(s, "(f6.3)") 0.0045d0
if (s /= " 0.004") error stop
write(s, "(f6.2)") 0.155d0
if (s /= "  0.15") error stop
write(s, "(f6.2)") -0.015d0
if (s /= " -0.01") error stop

! Above the half-way point: these still round away from zero
write(s, "(f6.2)") 0.025d0
if (s /= "  0.03") error stop
write(s, "(f6.3)") 0.0015d0
if (s /= " 0.002") error stop
write(s, "(f6.2)") -0.025d0
if (s /= " -0.03") error stop

! 0.035d0 * 100 is 3.5000000000000004, above the tie and not a tie itself
write(s, "(f6.2)") 0.035d0
if (s /= "  0.04") error stop

! A real(4) value is scaled as a double, so 0.0149999996 is below the tie
write(s, "(f6.2)") y
if (s /= "  0.01") error stop
end program
