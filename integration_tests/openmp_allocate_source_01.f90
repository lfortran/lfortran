program openmp_allocate_source_01
!$ use omp_lib
implicit none

integer, parameter :: dp = kind(1.0d0)
integer :: n, i, tid, nt
real(dp) :: res, expected
real(dp), allocatable :: beta(:), b1(:), b2(:,:), m1(:), shared_arr(:)
real(dp), allocatable :: s
character(:), allocatable :: str
character(len=5), allocatable :: str5
real(dp) :: a1(4), a2(2, 3)
real(dp) :: thread_sums(4), thread_scalars(4), seen_shared(4)
integer :: iter, loop_res(4), str_lens(4)
logical :: seen_alloc(4)

! 1. PRIVATE allocatable array with scalar SOURCE= inside SINGLE
n = 3
res = -1.0_dp
!$omp parallel default(none) shared(n, res) private(beta) num_threads(4)
!$omp single
allocate(beta(n), source=42.0_dp)
res = sum(beta)
deallocate(beta)
!$omp end single
!$omp end parallel
if (abs(res - 126.0_dp) > 1.0e-12_dp) error stop 1

! 2. PRIVATE allocatable array with thread-dependent scalar SOURCE= across threads
n = 4
thread_sums = -1.0_dp
nt = 1
!$omp parallel default(none) shared(n, thread_sums, nt) private(beta, tid) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp single
!$ nt = omp_get_num_threads()
!$omp end single
allocate(beta(n), source=real(tid + 1, dp) * 10.0_dp)
thread_sums(tid + 1) = sum(beta)
deallocate(beta)
!$omp end parallel
do i = 1, nt
    expected = real(n, dp) * real(i, dp) * 10.0_dp
    if (abs(thread_sums(i) - expected) > 1.0e-12_dp) error stop 2
end do

! 3. PRIVATE 1D and 2D allocatable arrays with array SOURCE= and MOLD=
a1 = [1.5_dp, 2.5_dp, 3.5_dp, 4.5_dp]
a2 = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp], [2, 3])
thread_sums = -1.0_dp
nt = 1
!$omp parallel default(none) shared(a1, a2, thread_sums, nt) private(b1, b2, m1, tid) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp single
!$ nt = omp_get_num_threads()
!$omp end single
allocate(b1, source=a1)
allocate(b2, source=a2)
allocate(m1, mold=a1)
if (size(b1) /= 4) error stop 3
if (size(b2, 1) /= 2 .or. size(b2, 2) /= 3) error stop 4
if (size(m1) /= 4) error stop 5
m1 = real(tid + 1, dp)
thread_sums(tid + 1) = sum(b1) + sum(b2) + sum(m1)
deallocate(b1, b2, m1)
!$omp end parallel
do i = 1, nt
    expected = 12.0_dp + 21.0_dp + 4.0_dp * real(i, dp)
    if (abs(thread_sums(i) - expected) > 1.0e-12_dp) error stop 6
end do

! 4. PRIVATE allocatable scalar with SOURCE=
thread_scalars = -1.0_dp
nt = 1
!$omp parallel default(none) shared(thread_scalars, nt) private(s, tid) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp single
!$ nt = omp_get_num_threads()
!$omp end single
allocate(s, source=3.5_dp * real(tid + 1, dp))
thread_scalars(tid + 1) = s
deallocate(s)
!$omp end parallel
do i = 1, nt
    expected = 3.5_dp * real(i, dp)
    if (abs(thread_scalars(i) - expected) > 1.0e-12_dp) error stop 7
end do

! 5. SHARED allocatable array with scalar SOURCE= inside SINGLE
n = 5
seen_shared = -1.0_dp
nt = 1
!$omp parallel default(none) shared(n, shared_arr, seen_shared, nt) private(tid) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp single
!$ nt = omp_get_num_threads()
allocate(shared_arr(n), source=7.5_dp)
!$omp end single
seen_shared(tid + 1) = sum(shared_arr)
!$omp barrier
!$omp single
deallocate(shared_arr)
!$omp end single
!$omp end parallel
do i = 1, nt
    if (abs(seen_shared(i) - 37.5_dp) > 1.0e-12_dp) error stop 8
end do

! 6. FIRSTPRIVATE allocatable scalar (allocated and unallocated on entry)
allocate(s, source=11.25_dp)
thread_scalars = -1.0_dp
nt = 1
!$omp parallel default(none) shared(thread_scalars, nt) firstprivate(s) private(tid) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp single
!$ nt = omp_get_num_threads()
!$omp end single
if (.not. allocated(s)) error stop 11
thread_scalars(tid + 1) = s + real(tid, dp)
!$omp end parallel
do i = 1, nt
    if (abs(thread_scalars(i) - (11.25_dp + real(i - 1, dp))) > 1.0e-12_dp) error stop 12
end do
deallocate(s)

seen_alloc = .true.
nt = 1
!$omp parallel default(none) shared(seen_alloc, nt) firstprivate(s) private(tid) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp single
!$ nt = omp_get_num_threads()
!$omp end single
seen_alloc(tid + 1) = allocated(s)
!$omp end parallel
do i = 1, nt
    if (seen_alloc(i)) error stop 13
end do

! 7. PRIVATE allocatable scalar in a loop alternating allocated/unallocated
do iter = 1, 2
    if (iter == 1) allocate(s, source=5.0_dp)
    seen_alloc = .false.
    nt = 1
    !$omp parallel default(none) shared(seen_alloc, nt) private(s, tid) num_threads(4)
    tid = 0
    !$ tid = omp_get_thread_num()
    !$omp single
    !$ nt = omp_get_num_threads()
    !$omp end single
    seen_alloc(tid + 1) = allocated(s)
    !$omp end parallel
    do i = 1, nt
        if (iter == 1 .and. .not. seen_alloc(i)) error stop 14
        if (iter == 2 .and. seen_alloc(i)) error stop 15
    end do
    if (iter == 1) deallocate(s)
end do

! 8. PRIVATE deferred-length and FIRSTPRIVATE explicit-length allocatable character scalars
allocate(str5, source="hello")
str_lens = -1
nt = 1
!$omp parallel default(none) shared(str_lens, nt) private(str, tid) firstprivate(str5) num_threads(4)
tid = 0
!$ tid = omp_get_thread_num()
!$omp single
!$ nt = omp_get_num_threads()
!$omp end single
allocate(str, source="world")
if (.not. allocated(str5)) error stop 16
if (str5 /= "hello" .or. str /= "world") error stop 17
str_lens(tid + 1) = len(str) + len(str5)
deallocate(str)
!$omp end parallel
do i = 1, nt
    if (str_lens(i) /= 10) error stop 18
end do
deallocate(str5)

! 9. Labeled DO loop under !$omp parallel do and labeled statement inside !$omp parallel
loop_res = 0
!$omp parallel do default(none) shared(loop_res) private(i) num_threads(4)
10 do i = 1, 4
    loop_res(i) = i * 3
end do
!$omp end parallel do
if (any(loop_res /= [3, 6, 9, 12])) error stop 19

res = 0.0_dp
!$omp parallel default(none) shared(res) num_threads(4)
!$omp single
goto 20
res = -99.0_dp
20 res = 7.0_dp
!$omp end single
!$omp end parallel
if (abs(res - 7.0_dp) > 1.0e-12_dp) error stop 20

print *, "ok"
end program openmp_allocate_source_01
