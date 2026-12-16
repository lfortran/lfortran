program openmp_sections_firstprivate_01
! The firstprivate and private scalars of a sections construct nested in a
! parallel region are copies: the sections never write the originals
implicit none
integer :: k, r2, r3
logical :: l
k = 4
l = .true.
r2 = 0
r3 = 0
!$omp parallel num_threads(4) shared(k, l, r2, r3)
!$omp sections firstprivate(k) private(l)
!$omp section
k = k + 1
r2 = k
!$omp section
l = .false.
if (.not. l) r3 = 1
!$omp end sections
!$omp end parallel
print *, r2, r3, k, l
if (r2 /= 5) error stop "firstprivate(k) not initialized from k"
if (r3 /= 1) error stop "r3"
if (k /= 4) error stop "sections firstprivate(k) modified shared k"
if (.not. l) error stop "sections private(l) modified shared l"
end program
