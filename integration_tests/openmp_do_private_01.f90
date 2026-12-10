program openmp_do_private_01
! The private scalars of a worksharing do nested in a parallel region are
! copies of the thread: the loop never writes the shared originals
implicit none
integer :: j, t, s
real :: x
t = -1
x = -2.0
s = 0
!$omp parallel num_threads(4) shared(t, x, s)
!$omp do private(j, t, x) reduction(+:s)
do j = 1, 100
    t = j
    x = real(t)
    s = s + t + int(x)
end do
!$omp end do
!$omp end parallel
print *, t, x, s
if (t /= -1) error stop "do private(t) modified shared t"
if (abs(x + 2.0) > 1e-6) error stop "do private(x) modified shared x"
if (s /= 10100) error stop "wrong reduction result"

! An orphaned do construct also gives its private variables copies
s = 0
!$omp do private(t)
do j = 1, 4
    t = j
    s = s + t
end do
!$omp end do
print *, t, s
if (t /= -1) error stop "orphaned do private(t) modified t"
if (s /= 10) error stop "wrong orphaned sum"
end program
