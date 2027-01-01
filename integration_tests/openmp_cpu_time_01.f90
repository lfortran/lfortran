program openmp_cpu_time_01
! CPU_TIME and MVBITS on variables shared by an OpenMP region
! (reduced from direct_calc.f90 of DDSCAT)
implicit none
real :: t0, t1
real(8) :: t2
integer :: i, s, bits
call cpu_time(t0)
t1 = -1
t2 = -1
bits = 0
s = 0
!$omp parallel do private(i) reduction(+:s)
do i = 1, 4
    s = s + i
    if (i == 4) then
        call cpu_time(t1)
        call cpu_time(t2)
        call mvbits(i, 2, 1, bits, 3)
    end if
end do
!$omp end parallel do
if (s /= 10) error stop 1
if (t1 < t0) error stop 2
if (t2 < 0) error stop 3
if (bits /= 8) error stop 4
print *, "ok"
end program
