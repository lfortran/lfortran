program openmp_single_shared_01
!$ use omp_lib
implicit none

integer :: n, n2, i, tid, nt, chunk
integer(8) :: n8, j8
real :: x
logical :: flag
integer, allocatable :: a(:)
integer :: seen_n(4), seen_n2(4), b(10)
integer(8) :: seen_n8(4)
real :: seen_x(4)
logical :: seen_flag(4)

! 1. SHARED scalar modified in SINGLE + ALLOCATE(a(n)) + OMP DO loop bound
n = 0
!$omp parallel default(none) shared(n, a) private(i) num_threads(4)
!$omp single
n = 5
allocate(a(n))
a = 0
!$omp end single
!$omp do
do i = 1, n
    a(i) = i * 10
end do
!$omp end do
!$omp end parallel
if (n /= 5) error stop 1
if (size(a) /= 5) error stop 2
if (any(a /= [10, 20, 30, 40, 50])) error stop 3
deallocate(a)

! 2. SHARED integer, integer(8), real, logical scalars written in SINGLE,
!    read by every thread after implicit barrier, and used as loop/chunk bounds
n = 0
n8 = 0_8
x = 0.0
flag = .false.
chunk = 0
seen_n = -1
seen_n8 = -1_8
seen_x = -1.0
seen_flag = .false.
b = 0
nt = 1
!$omp parallel default(none) shared(n, n8, x, flag, chunk, seen_n, seen_n8, seen_x, seen_flag, b, nt) &
!$omp& private(i, j8, tid) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp single
!$ nt = omp_get_num_threads()
n = 6
n8 = 10_8
x = 3.5
flag = .true.
chunk = 2
!$omp end single
seen_n(tid + 1) = n
seen_n8(tid + 1) = n8
seen_x(tid + 1) = x
seen_flag(tid + 1) = flag
!$omp do schedule(static, chunk)
do j8 = 1_8, n8
    b(j8) = int(j8)
end do
!$omp end do
!$omp end parallel
if (n /= 6) error stop 4
if (n8 /= 10_8) error stop 5
if (abs(x - 3.5) > 1.0e-6) error stop 6
if (.not. flag) error stop 7
if (chunk /= 2) error stop 8
do i = 1, nt
    if (seen_n(i) /= 6) error stop 9
    if (seen_n8(i) /= 10_8) error stop 10
    if (abs(seen_x(i) - 3.5) > 1.0e-6) error stop 11
    if (.not. seen_flag(i)) error stop 12
end do
if (any(b /= [1, 2, 3, 4, 5, 6, 7, 8, 9, 10])) error stop 13

! 3. SHARED scalar written in MASTER + BARRIER, read by all threads and used as loop bound
n2 = 0
seen_n2 = -1
b = 0
nt = 1
!$omp parallel default(none) shared(n2, seen_n2, b, nt) private(i, tid) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp master
!$ nt = omp_get_num_threads()
n2 = 8
!$omp end master
!$omp barrier
seen_n2(tid + 1) = n2
!$omp do
do i = 1, n2
    b(i) = i * 2
end do
!$omp end do
!$omp end parallel
if (n2 /= 8) error stop 14
do i = 1, nt
    if (seen_n2(i) /= 8) error stop 15
end do
if (any(b(1:8) /= [2, 4, 6, 8, 10, 12, 14, 16])) error stop 16
if (any(b(9:10) /= 0)) error stop 17

! 4. SHARED chunk in schedule(dynamic, chunk) and DEALLOCATE inside SINGLE
allocate(a(4))
a = [1, 2, 3, 4]
chunk = 0
b = 0
!$omp parallel default(none) shared(a, chunk, b) private(i) num_threads(4)
!$omp single
if (sum(a) /= 10) error stop 18
deallocate(a)
chunk = 2
!$omp end single
!$omp do schedule(dynamic, chunk)
do i = 1, 10
    b(i) = i * 3
end do
!$omp end do
!$omp end parallel
if (allocated(a)) error stop 19
if (chunk /= 2) error stop 20
if (any(b /= [3, 6, 9, 12, 15, 18, 21, 24, 27, 30])) error stop 21

print *, "ok"
end program openmp_single_shared_01
