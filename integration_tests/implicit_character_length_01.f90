! The length in an IMPLICIT CHARACTER statement: absent, a constant
! expression, zero and negative.
module implicit_character_length_01_mod
implicit none
integer, parameter :: n = 3
end module

subroutine lengths()
use implicit_character_length_01_mod
implicit character (a), character(len=2 + 1) (b), character(n*2) (c), &
    character(0) (d), character(-2) (e), character(len=n) (f), character*4 (g)
a1 = 'xyz'
b1 = 'vwxyz'
c1 = 'stuvwxyz'
d1 = 'xyz'
e1 = 'xyz'
f1 = 'vwxyz'
g1 = 'vwxyz'
if (len(a1) /= 1 .or. a1 /= 'x') error stop
if (len(b1) /= 3 .or. b1 /= 'vwx') error stop
if (len(c1) /= 6 .or. c1 /= 'stuvwx') error stop
if (len(d1) /= 0 .or. len(e1) /= 0) error stop
if (len(f1) /= 3 .or. f1 /= 'vwx') error stop
if (len(g1) /= 4 .or. g1 /= 'vwxy') error stop
end subroutine

program implicit_character_length_01
call lengths()
end program
