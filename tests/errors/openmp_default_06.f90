program openmp_default_06
implicit none
integer :: a(10), i
!$omp parallel shared(a)
!$omp do default(private)
do i = 1, 10
    a(i) = i
end do
!$omp end do
!$omp end parallel
end program
