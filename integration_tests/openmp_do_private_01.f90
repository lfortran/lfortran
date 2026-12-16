program openmp_do_private_01
! The private scalars of a worksharing do nested in a parallel region are
! copies of the thread: the loop never writes the shared originals
implicit none
integer :: i, j, k, t, s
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

! Each thread's firstprivate copy starts from the shared value; the body
! modifies the copy, but mod(k, 1000) keeps the sum deterministic
k = 7
s = 0
!$omp parallel num_threads(4) shared(k, s)
!$omp do firstprivate(k) reduction(+:s)
do j = 1, 100
    s = s + mod(k, 1000)
    k = k + 1000
end do
!$omp end do
!$omp end parallel
print *, k, s
if (k /= 7) error stop "do firstprivate(k) modified shared k"
if (s /= 700) error stop "do firstprivate(k) copy not initialized from k"

! Private scalars with a dynamic schedule and with collapse(2)
t = -1
s = 0
!$omp parallel num_threads(4) shared(t, s)
!$omp do private(t) schedule(dynamic, 3) reduction(+:s)
do j = 1, 50
    t = 2*j
    s = s + t
end do
!$omp end do
!$omp do collapse(2) private(t, i, j) reduction(+:s)
do i = 1, 5
    do j = 1, 4
        t = 1
        s = s + t
    end do
end do
!$omp end do
!$omp end parallel
print *, t, s
if (t /= -1) error stop "dynamic/collapse do private(t) modified shared t"
if (s /= 2570) error stop "wrong dynamic/collapse sum"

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
