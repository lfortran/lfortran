program openmp_if_01
implicit none
integer :: x
!$omp parallel
!$omp single if(.true.)
x = 1
!$omp end single
!$omp end parallel
end program
