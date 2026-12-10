module openmp_136_mod
implicit none
integer, save :: tp = 0
!$omp threadprivate(tp) ! thread-local variable
end module openmp_136_mod

program openmp_136
! Trailing `!` comments on OpenMP directive and continuation lines
use openmp_136_mod, only: tp
implicit none
integer :: i, s, a(4)

tp = 42

!$omp parallel ! parallel region
!$omp barrier ! sync threads
!$omp end parallel ! end parallel region

a = 0
!$omp parallel do private(i) ! fill array
do i = 1, 4
    a(i) = i
end do
!$omp end parallel do! end parallel do without space before comment
if (sum(a) /= 10) error stop

s = 0
!$omp parallel do & ! continuation with trailing comment
!$omp& private(i) &! continuation without space before comment
! standalone comment between continued directive lines
!$omp reduction(+:s) ! final line comment
do i = 1, 10
    s = s + i
end do
!$omp end parallel do ! done
if (s /= 55) error stop

if (tp /= 42) error stop
print *, sum(a), s, tp
end program openmp_136
