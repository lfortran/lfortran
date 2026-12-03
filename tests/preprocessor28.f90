program preprocessor28
! An empty operand of ## in an #if expression is a placemarker (C11
! 6.10.3.3p2-3): pasting it to a token leaves the token unchanged. GFortran
! rejects ## in #if, so this is not an integration test.
implicit none
#define glue(a, b) a ## b
#define ONE 1
#define sub(a, b) 9 - a ## b
integer :: r
r = 0
#if glue(, 3) == 3
r = r + 1
#endif
#if glue(3, ) == 3
r = r + 2
#endif
#if glue(O, NE) == 1
r = r + 4
#endif
#if glue(1, 2) == 12
r = r + 8
#endif
#if glue(, ) + 16 == 16
r = r + 16
#endif
#if sub(, 4) == 5 && sub(, ) 4 == 5
r = r + 32
#endif
print *, r
end program
