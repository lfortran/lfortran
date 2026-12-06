program line_directive_02
! Line markers with flags, #line without a file name and several directives
! in one file: each diagnostic is reported at the logical file and line in
! effect there (#581)
integer :: x
# 10 "first.f90"
x = 'a'
#line 20
x = 'b'
# 30 "second.f90" 1 3
x = 'c'
end program
