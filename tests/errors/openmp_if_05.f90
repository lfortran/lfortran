program openmp_if_05
implicit none
integer :: x
!$omp parallel if()
x = 1
!$omp end parallel
end program
