#define N 1
#define M 2
#define K 3
! The run-time traceback of preprocessed source must report the lines of
! the original file, not of the preprocessed code (#18227)
program runtime_stacktrace_03
implicit none
integer :: x
x = N + M + K
call check(x)
contains
subroutine check(i)
integer, intent(in) :: i
if (i == 6) error stop "stop on line 14"
end subroutine
end program
