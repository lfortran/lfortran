program openmp_if_06
implicit none
integer :: x
!$omp parallel if(1 + )
x = 1
!$omp end parallel
end program
