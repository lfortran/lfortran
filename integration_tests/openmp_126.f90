program openmp_126
! Line markers between continued OpenMP directive lines
implicit none
integer :: i, n, m
n = 0
!$omp parallel do &
# 7 "openmp_126.f90"
!$omp& reduction(+:n)
do i = 1, 10
    n = n + i
end do
!$omp end parallel do
print *, n
if (n /= 55) error stop

m = 0
!$omp parallel do &
!$omp private(i) &
# 19
!$omp reduction(+:m)
do i = 1, 20
    m = m + i
end do
!$omp end parallel do
print *, m
if (m /= 210) error stop
end program
