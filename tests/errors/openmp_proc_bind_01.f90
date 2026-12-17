program openmp_proc_bind_01
implicit none
integer :: x
!$omp parallel proc_bind(nearest)
x = 1
!$omp end parallel
end program
