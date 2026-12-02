program runtime_stacktrace_04
! Code from an INCLUDE file must be attributed to that file in the debug
! information, at its line in that file (#19633)
implicit none
call check(6)
contains
subroutine check(i)
integer, intent(in) :: i
include "runtime_stacktrace_04.inc"
end subroutine
end program
