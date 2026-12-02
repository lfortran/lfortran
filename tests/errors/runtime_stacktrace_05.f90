program runtime_stacktrace_05
use runtime_stacktrace_05_module, only: check
implicit none
integer :: j
do j = 1, 5
    call check(j)
end do
end program
