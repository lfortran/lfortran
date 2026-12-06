! A form feed or a vertical tab (written as 0x0C and 0x0B bytes in this
! file) around `##` or after `#` in a macro replacement list is white
! space: the operands are still pasted or stringized (#19853)
program cpp_pre_181
implicit none
integer :: xy, one2, xone
character(len=2) :: s
#define ONE 99
#define CATF(a,b) a##b
#define CATV(a,b) a##b
#define CATM(a,b) a ##  b
#define STRF(a) #a
#define STRV(a) #a
xy = 3
one2 = 12
xone = 4
if (CATF(x,y) /= 3) error stop 1
if (CATV(x,y) /= 3) error stop 2
if (CATM(x,y) /= 3) error stop 3
if (CATF(ONE,2) /= 12) error stop 4
if (CATV(x,ONE) /= 4) error stop 5
s = STRF(hi)
if (s /= "hi") error stop 6
s = STRV(ok)
if (s /= "ok") error stop 7
print *, CATF(x,y), CATV(x,ONE), STRF(hi), STRV(ok)
end program
