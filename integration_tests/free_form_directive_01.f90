program free_form_directive_01
! Without --cpp, a line with `#` in column 1 between continuation lines is
! ignored with a warning, also inside a continued character literal
implicit none
character(6) :: s
character(8) :: t
integer :: x
s = 'abc&
#ifdef X
&def'
if (s /= 'abcdef') error stop
s = "abc&
#endif
&def"
if (s /= 'abcdef') error stop
t = 'ab&
#ifdef X
#define Y 1
&cd&
#else
&efgh'
if (t /= 'abcdefgh') error stop
x = 1 + &
#ifdef X
2
if (x /= 3) error stop
x = 1 + &
#ifdef X
! c
& 2
if (x /= 3) error stop
x = 1 + &
#ifdef X

  2
if (x /= 3) error stop
print *, s, t, x
end program
