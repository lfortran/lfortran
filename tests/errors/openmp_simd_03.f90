program openmp_simd_03
implicit none
integer :: i, j
integer :: w(2)
integer :: a(100)
!$omp parallel do private(i)
do j = 1, 100
    !$omp simd private(w)
    do i = 1, 2
        w(i) = i + j
    end do
    a(j) = w(1) + w(2)
end do
!$omp end parallel do
print *, a(1)
end program
