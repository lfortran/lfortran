module openmp_shared_local_array_01_mod
   implicit none
contains
   subroutine sum_assumed(a, total)
      integer, intent(in) :: a(:)
      integer, intent(out) :: total
      integer :: i
      total = 0
      do i = 1, size(a)
         total = total + a(i)
      end do
   end subroutine

   subroutine sum_explicit(a, total)
      integer, intent(in) :: a(4)
      integer, intent(out) :: total
      total = a(1) + a(2) + a(3) + a(4)
   end subroutine

   integer function sum_assumed_fn(a) result(total)
      integer, intent(in) :: a(:)
      integer :: i
      total = 0
      do i = 1, size(a)
         total = total + a(i)
      end do
   end function

   integer function sum_explicit_fn(a) result(total)
      integer, intent(in) :: a(4)
      total = a(1) + a(2) + a(3) + a(4)
   end function

   subroutine test_conditional_fixed(do_scale, res)
      logical, intent(in) :: do_scale
      integer, intent(out) :: res
      integer, dimension(4) :: my_limits
      integer :: i, s1, s2, f1, f2

      my_limits(1) = 1
      my_limits(2) = 2
      my_limits(3) = 3
      my_limits(4) = 4
      res = 0
      s1 = 0
      s2 = 0
      f1 = 0
      f2 = 0

      if (do_scale) then
         !$omp parallel default(none) shared(my_limits, res, s1, s2, f1, f2) private(i) num_threads(4)
         !$omp do
         do i = 1, 4
            my_limits(i) = my_limits(i) * 2
         end do
         !$omp end do
         !$omp single
         call sum_assumed(my_limits, s1)
         call sum_explicit(my_limits, s2)
         f1 = sum_assumed_fn(my_limits)
         f2 = sum_explicit_fn(my_limits)
         res = my_limits(1) + my_limits(2) + my_limits(3) + my_limits(4)
         !$omp end single
         !$omp end parallel
         if (s1 /= 20 .or. s2 /= 20 .or. f1 /= 20 .or. f2 /= 20) error stop 10
      else
         res = my_limits(1) + my_limits(2) + my_limits(3) + my_limits(4)
      end if
   end subroutine

   subroutine test_nondefault_bounds(run_omp, res)
      logical, intent(in) :: run_omp
      integer, intent(out) :: res
      integer, dimension(-1:2) :: arr
      integer :: i

      do i = -1, 2
         arr(i) = i + 2
      end do
      res = 0

      if (run_omp) then
         !$omp parallel default(none) shared(arr) private(i) num_threads(4)
         !$omp do
         do i = -1, 2
            arr(i) = arr(i) * 3
         end do
         !$omp end do
         !$omp end parallel
      end if
      res = arr(-1) + arr(0) + arr(1) + arr(2)
   end subroutine

   subroutine test_loop_2d(res)
      integer, intent(out) :: res
      integer, dimension(2, 3) :: mat
      integer :: iter, i, j

      mat = 0
      do iter = 1, 2
         !$omp parallel default(none) shared(mat, iter) private(i, j) num_threads(4)
         !$omp do collapse(2)
         do j = 1, 3
            do i = 1, 2
               mat(i, j) = mat(i, j) + iter * (i + j)
            end do
         end do
         !$omp end do
         !$omp end parallel
      end do

      res = 0
      do j = 1, 3
         do i = 1, 2
            res = res + mat(i, j)
         end do
      end do
   end subroutine

   subroutine test_auto_and_alloc(n, run_omp, res_auto, res_alloc)
      integer, intent(in) :: n
      logical, intent(in) :: run_omp
      integer, intent(out) :: res_auto, res_alloc
      integer, dimension(n) :: auto_arr
      integer, allocatable :: alloc_arr(:)
      integer :: i

      allocate(alloc_arr(n))
      do i = 1, n
         auto_arr(i) = i
         alloc_arr(i) = i * 10
      end do

      if (run_omp) then
         !$omp parallel default(none) shared(auto_arr, alloc_arr, n) private(i) num_threads(4)
         !$omp do
         do i = 1, n
            auto_arr(i) = auto_arr(i) + 1
            alloc_arr(i) = alloc_arr(i) + 1
         end do
         !$omp end do
         !$omp end parallel
      end if

      res_auto = sum(auto_arr)
      res_alloc = sum(alloc_arr)
      if (.not. allocated(alloc_arr)) error stop 20
      deallocate(alloc_arr)
   end subroutine
end module

program openmp_shared_local_array_01
   use openmp_shared_local_array_01_mod
   implicit none
   integer :: r, r1, r2

   call test_conditional_fixed(.true., r)
   if (r /= 20) error stop 1

   call test_conditional_fixed(.false., r)
   if (r /= 10) error stop 2

   call test_nondefault_bounds(.true., r)
   if (r /= 30) error stop 3

   call test_nondefault_bounds(.false., r)
   if (r /= 10) error stop 4

   call test_loop_2d(r)
   ! sum_{i=1..2, j=1..3} (i+j) = (2+3+4) + (3+4+5) = 21; times (1+2) = 63
   if (r /= 63) error stop 5

   call test_auto_and_alloc(4, .true., r1, r2)
   if (r1 /= 14 .or. r2 /= 104) error stop 6

   call test_auto_and_alloc(4, .false., r1, r2)
   if (r1 /= 10 .or. r2 /= 100) error stop 7

   print *, "ok"
end program
