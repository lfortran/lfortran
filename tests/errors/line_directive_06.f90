# 42 "logical.f90"
program line_directive_06
! A line marker on line 1 of a file that starts with a UTF-8 byte order mark
! sets the logical file and line, with and without --cpp (#19777)
integer :: x
    x = 'a'
end program
