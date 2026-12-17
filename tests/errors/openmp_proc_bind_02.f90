program openmp_proc_bind_02
implicit none
integer :: i, a(10)
!$omp parallel
!$omp do proc_bind(close)
do i = 1, 10
    a(i) = i
end do
!$omp end do
!$omp end parallel
end program
