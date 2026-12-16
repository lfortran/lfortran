program openmp_single_private_01
! The private and firstprivate scalars of a single construct nested in a
! parallel region are copies: the construct never writes the originals
implicit none
integer :: k, m, r1, r2
k = 4
m = 7
r1 = 0
r2 = 0
!$omp parallel num_threads(4) shared(k, m, r1, r2)
!$omp single private(k) firstprivate(m)
k = 9
m = m + 1
r1 = k
r2 = m
!$omp end single
!$omp end parallel
print *, r1, r2, k, m
if (r1 /= 9) error stop "r1"
if (r2 /= 8) error stop "firstprivate(m) not initialized from m"
if (k /= 4) error stop "single private(k) modified shared k"
if (m /= 7) error stop "single firstprivate(m) modified shared m"
end program
