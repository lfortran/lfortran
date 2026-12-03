module runtime_stacktrace_05_module
! A procedure of a used module must be attributed to this file in the debug
! information, at its line in this file, not to the program that uses it
implicit none
contains

subroutine check(i)
integer, intent(in) :: i
if (i == 3) error stop "stop on line 9 of the module file"
end subroutine

end module
