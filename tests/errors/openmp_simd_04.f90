module openmp_simd_04_m
implicit none
contains
subroutine work(j, a)
integer, intent(in) :: j
integer, intent(out) :: a
integer :: i
integer :: w(2) = 0
!$omp simd private(w)
do i = 1, 2
    w(i) = i + j
end do
a = w(1) + w(2)
end subroutine
end module

program openmp_simd_04
use openmp_simd_04_m
implicit none
integer :: j
integer :: a(100)
!$omp parallel do
do j = 1, 100
    call work(j, a(j))
end do
!$omp end parallel do
print *, a(1)
end program
