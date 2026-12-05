program line_directive_05
! The debug information uses the logical file and line set by a line
! directive (#581)
implicit none
call s()
contains
#line 100 "virtual.f90"
subroutine s()
error stop
end subroutine
end program
