program preprocess_02
! Without --cpp, directive lines in a continued character literal are
! ignored with a warning, just like outside of it
implicit none
character(6) :: s
s = 'abc&
#ifdef X
&d&
#endif
&ef'
print *, s
end program
