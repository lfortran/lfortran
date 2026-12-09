program openmp_if_04
implicit none
integer :: x
!$omp parallel if(task: .true.)
x = 1
!$omp end parallel
end program
