program openmp_lastprivate_02
implicit none
integer :: x
x = 0
!$omp parallel sections lastprivate(x)
!$omp section
x = 1
!$omp section
x = 2
!$omp end parallel sections
print *, x
end program
