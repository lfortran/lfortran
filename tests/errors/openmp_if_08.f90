program openmp_if_08
implicit none
logical :: cond(2)
integer :: x
cond = .true.
!$omp parallel if(cond)
x = 1
!$omp end parallel
end program
