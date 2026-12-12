program openmp_shared_pointer_01
!$ use omp_lib
   implicit none
   integer, target :: buf1(1), buf2(4), buf3(2:5)
   integer, pointer :: thr_c(:)
   integer, allocatable :: alloc_arr(:)
   real(8), target :: a(100), b(5)
   real(8), pointer :: p(:), q(:)
   integer :: ithread, nthreads, i
   logical :: assoc_ok(4), shape_ok(4)

   ! 1. Re-association of SHARED pointer array inside !$omp master + !$omp barrier
   buf1 = 0
   buf2 = 0
   assoc_ok = .false.
   shape_ok = .false.
   thr_c => buf1
   nthreads = 1
   !$omp parallel default(none) shared(thr_c, buf2, assoc_ok, shape_ok, nthreads) private(ithread) num_threads(4)
   ithread = 0
   !$ ithread = omp_get_thread_num()
   !$omp master
   !$ nthreads = omp_get_num_threads()
   thr_c => buf2
   !$omp end master
   !$omp barrier
   assoc_ok(ithread + 1) = associated(thr_c)
   shape_ok(ithread + 1) = (size(thr_c) == 4 .and. lbound(thr_c, 1) == 1 .and. ubound(thr_c, 1) == 4)
   thr_c(ithread + 1) = ithread + 10
   !$omp end parallel
   if (.not. associated(thr_c)) error stop 1
   if (size(thr_c) /= 4) error stop 2
   do i = 1, nthreads
      if (.not. assoc_ok(i)) error stop 3
      if (.not. shape_ok(i)) error stop 4
      if (buf2(i) /= i + 9) error stop 5
      if (thr_c(i) /= i + 9) error stop 6
   end do

   ! 2. Re-association with non-1 lower bound inside !$omp single (implicit barrier)
   buf3 = 0
   assoc_ok = .false.
   shape_ok = .false.
   nthreads = 1
   !$omp parallel default(none) shared(thr_c, buf3, assoc_ok, shape_ok, nthreads) private(ithread) num_threads(4)
   ithread = 0
   !$ ithread = omp_get_thread_num()
   !$omp single
   !$ nthreads = omp_get_num_threads()
   thr_c => buf3
   !$omp end single
   assoc_ok(ithread + 1) = associated(thr_c)
   shape_ok(ithread + 1) = (size(thr_c) == 4 .and. lbound(thr_c, 1) == 2 .and. ubound(thr_c, 1) == 5)
   thr_c(ithread + 2) = ithread + 20
   !$omp end parallel
   if (.not. associated(thr_c)) error stop 7
   if (size(thr_c) /= 4 .or. lbound(thr_c, 1) /= 2 .or. ubound(thr_c, 1) /= 5) error stop 8
   do i = 1, nthreads
      if (.not. assoc_ok(i)) error stop 9
      if (.not. shape_ok(i)) error stop 10
      if (buf3(i + 1) /= i + 19) error stop 11
      if (thr_c(i + 1) /= i + 19) error stop 12
   end do

   ! 3. Association from null to array section inside !$omp single, visible after region (#15796)
   do i = 1, 100
      a(i) = real(i, 8)
   end do
   b = 2.0d0
   nullify(p)
   !$omp parallel shared(p, a) num_threads(4)
   !$omp single
   p => a(3:10)
   !$omp end single
   if (.not. associated(p)) error stop 13
   if (size(p) /= 8) error stop 14
   !$omp end parallel
   if (.not. associated(p)) error stop 15
   if (size(p) /= 8) error stop 16
   if (abs(p(1) - 3.0d0) > 1.0d-12 .or. abs(p(8) - 10.0d0) > 1.0d-12) error stop 17

   ! 4. Re-association to strided section and then whole array (#15796)
   q => a(1:10)
   !$omp parallel shared(q, a) num_threads(1)
   q => a(1:100:10)
   !$omp end parallel
   if (size(q) /= 10) error stop 18
   if (abs(sum(q) - 460.0d0) > 1.0d-12) error stop 19

   !$omp parallel shared(q, b) num_threads(1)
   q => b
   !$omp end parallel
   if (size(q) /= 5) error stop 20
   if (abs(sum(q) - 10.0d0) > 1.0d-12) error stop 21

   ! 5. Nullify inside !$omp master + !$omp barrier
   !$omp parallel shared(q) num_threads(4)
   !$omp master
   nullify(q)
   !$omp end master
   !$omp barrier
   if (associated(q)) error stop 22
   !$omp end parallel
   if (associated(q)) error stop 23

   ! 6. SHARED allocatable array allocated inside !$omp master + !$omp barrier
   nthreads = 1
   !$omp parallel default(none) shared(alloc_arr, nthreads) private(ithread) num_threads(4)
   ithread = 0
   !$ ithread = omp_get_thread_num()
   !$omp master
   !$ nthreads = omp_get_num_threads()
   allocate(alloc_arr(nthreads))
   alloc_arr = 0
   !$omp end master
   !$omp barrier
   alloc_arr(ithread + 1) = ithread + 30
   !$omp end parallel
   if (.not. allocated(alloc_arr)) error stop 24
   if (size(alloc_arr) /= nthreads) error stop 25
   do i = 1, nthreads
      if (alloc_arr(i) /= i + 29) error stop 26
   end do

   ! 7. !$omp do reduction(+: alloc_arr) with size(alloc_arr) in loop bound
   alloc_arr = 0
   !$omp parallel shared(alloc_arr) num_threads(4)
   !$omp do reduction(+: alloc_arr)
   do i = 1, size(alloc_arr)
      alloc_arr(i) = alloc_arr(i) + i * 2
   end do
   !$omp end do
   !$omp end parallel
   do i = 1, nthreads
      if (alloc_arr(i) /= i * 2) error stop 27
   end do

   ! 8. Deallocation of SHARED allocatable array inside !$omp master + !$omp barrier
   !$omp parallel shared(alloc_arr) num_threads(4)
   !$omp master
   deallocate(alloc_arr)
   !$omp end master
   !$omp barrier
   if (allocated(alloc_arr)) error stop 28
   !$omp end parallel
   if (allocated(alloc_arr)) error stop 29

   ! 9. Nested !$omp parallel re-associating a SHARED pointer array
   thr_c => buf1
   !$omp parallel shared(thr_c, buf2) num_threads(2)
   !$omp master
   !$omp parallel shared(thr_c, buf2) num_threads(1)
   thr_c => buf2
   !$omp end parallel
   !$omp end master
   !$omp barrier
   if (.not. associated(thr_c) .or. size(thr_c) /= 4) error stop 30
   !$omp end parallel
   if (.not. associated(thr_c) .or. size(thr_c) /= 4) error stop 31

   print *, "ok"
end program openmp_shared_pointer_01
