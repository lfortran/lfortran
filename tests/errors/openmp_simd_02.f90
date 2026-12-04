program openmp_simd_02
implicit none
integer :: i
integer :: a(100)
a = 1
!$omp simd safelen(4)
do i = 5, 100
    a(i) = a(i - 4) + 1
end do
print *, a(100)
end program
