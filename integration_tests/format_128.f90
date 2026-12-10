program format_128
! F editing converts the exact binary value and resolves an exact tie by the
! rounding mode. The values below are binary fractions, so each is an exact
! decimal tie at the requested width: RN takes the even digit, RC rounds away
! from zero (F2023 13.7.2.3.8).
implicit none
character(len=40) :: s
real(8) :: x(4) = [0.546875d0, 0.765625d0, 0.296875d0, 0.921875d0]

! The default mode rounds a tie to even, as RN does
write(s, "(4f9.5)") x
print "(a)", trim(s)
if (s /= "  0.54688  0.76562  0.29688  0.92188") error stop
write(s, "(rn,4f9.5)") x
if (s /= "  0.54688  0.76562  0.29688  0.92188") error stop
write(s, "(rc,4f9.5)") x
print "(a)", trim(s)
if (s /= "  0.54688  0.76563  0.29688  0.92188") error stop

! Scaling by an exact power of ten keeps every digit of an exact value
write(s, "(f20.18)") 2.5d0
print "(a)", trim(s)
if (s /= "2.500000000000000000") error stop
write(s, "(f22.20)") 0.125d0
if (s /= "0.12500000000000000000") error stop

! Ties at a single digit, both signs
write(s, "(rn,f4.1)") 0.25
if (s /= " 0.2") error stop
write(s, "(rn,f4.1)") -0.25
if (s /= "-0.2") error stop
write(s, "(rc,f4.1)") 0.25
if (s /= " 0.3") error stop
write(s, "(rn,f5.2)") 0.125
if (s /= " 0.12") error stop
write(s, "(rn,f4.0)") 2.5
if (s /= "  2.") error stop

! A tie whose kept digit is already odd rounds up under RN
write(s, "(rn,f4.1)") 0.75
if (s /= " 0.8") error stop

! The ROUND= specifier selects the same mode as the RN descriptor
write(s, "(f4.1)", round="nearest") 0.25
if (s /= " 0.2") error stop

! RU and RZ are unaffected by the tie handling
write(s, "(ru,f4.1)") 0.25
if (s /= " 0.3") error stop
write(s, "(rz,f4.1)") 0.25
if (s /= " 0.2") error stop
end program
