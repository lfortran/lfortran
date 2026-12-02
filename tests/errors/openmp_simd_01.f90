program openmp_simd_01
implicit none
integer :: x
!$omp simd
x = 1
print *, x
end program
