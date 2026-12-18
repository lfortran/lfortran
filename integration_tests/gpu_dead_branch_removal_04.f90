program gpu_dead_branch_removal_04
! With --gpu-allow-cpu-fallback and without --fast, a loop with a statement
! that the device cannot run, here a WRITE to an internal file, runs on the
! CPU, also when a named constant shows that the statement never runs.
implicit none
logical, parameter :: debug = .false.
integer, parameter :: n = 4096
integer :: i
real :: a(n)
character(len=20) :: s
s = ""
do concurrent (i = 1:n)
    block
        real :: t
        t = real(i)
        if (debug) write(s, '(f10.3)') t
        a(i) = 2*t
    end block
end do
if (abs(sum(a) - real(n)*real(n + 1)) > 1.0) error stop 1
if (s /= "") error stop 2
print *, "ok"
end program
