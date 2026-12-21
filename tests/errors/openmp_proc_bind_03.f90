program openmp_proc_bind_03
implicit none
integer :: x
!$omp parallel proc_bind(close) proc_bind(spread)
x = 1
!$omp end parallel
end program
