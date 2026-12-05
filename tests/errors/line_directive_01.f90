program line_directive_01
! Diagnostics after `#line N "file"` are reported at the logical file and
! line it sets, with and without --cpp (#581)
#line 42 "foo.f90"
integer :: x
x = 'a'
end program
