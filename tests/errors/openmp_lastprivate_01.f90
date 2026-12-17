program openmp_lastprivate_01
implicit none
integer :: i
integer :: a(3)
a = 0
!$omp parallel do lastprivate(a)
do i = 1, 4
    a = i
end do
!$omp end parallel do
print *, a
end program
