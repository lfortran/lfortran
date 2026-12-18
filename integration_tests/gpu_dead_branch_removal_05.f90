module gpu_dead_branch_removal_05_m
implicit none
logical, parameter :: debug = .false.
contains
    subroutine trace(msg, i)
        character(len=*), intent(in) :: msg
        integer, intent(in) :: i
        if (debug) print *, msg, i
    end subroutine
end module

program gpu_dead_branch_removal_05
! With --gpu-allow-cpu-fallback and without --fast, a loop that calls a
! subroutine with a statement that the device cannot run, here a PRINT, runs
! on the CPU, also when a named constant shows that the statement never runs.
use gpu_dead_branch_removal_05_m
implicit none
integer, parameter :: n = 4096
integer :: i
real :: a(n)
!$omp parallel do
do i = 1, n
    a(i) = 2*real(i)
    call trace("i =", i)
end do
!$omp end parallel do
if (abs(sum(a) - real(n)*real(n + 1)) > 1.0) error stop 1
print *, "ok"
end program
