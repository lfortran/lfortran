program openmp_if_03
implicit none
integer :: x
!$omp parallel if
x = 1
!$omp end parallel
end program
