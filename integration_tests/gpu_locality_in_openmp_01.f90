! A do concurrent the device runs inside an OpenMP construct the host
! threads run. Each iteration of the loop has its own scalar `s`, its own
! index `k` of the inner DO loop and its own array `t`, which every
! iteration defines whole before it references them: the kernel keeps them
! as locals of each thread, as for the same loop outside the construct. The
! value one iteration gives `last` is kept after the loop. The kernel of
! the loop under --openmp is a gpu_cuda_kernel reference test (tests.toml).
program gpu_locality_in_openmp_01
implicit none
integer, parameter :: n = 64, m = 4
real :: x(n), g(m, n), t(m), s, last
integer :: j, k
do j = 1, n
    x(j) = j
end do
last = -1
!$omp parallel
!$omp single
do concurrent (j = 1:n)
    s = x(j) * 2
    do k = 1, m
        t(k) = s + k
    end do
    g(:, j) = t(m:1:-1)
    if (j == 7) last = s
end do
!$omp end single
!$omp end parallel
print *, sum(g), last
if (abs(sum(g) - (8*2080 + 64*10)) > 1e-2) error stop 1
if (abs(last - 14) > 1e-6) error stop 2
do j = 1, n
    do k = 1, m
        if (abs(g(k, j) - (2*x(j) + m + 1 - k)) > 1e-4) error stop 3
    end do
end do
print *, "ok"
end program
