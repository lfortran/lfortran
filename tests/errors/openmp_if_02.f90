program openmp_if_02
implicit none
integer :: x
!$omp parallel if(.true.) if(.false.)
x = 1
!$omp end parallel
end program
