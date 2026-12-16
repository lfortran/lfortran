module openmp_assumed_size_01_mod
   implicit none
contains

   subroutine scale_1d(rho, rs, n)
      real(8), dimension(*), intent(in) :: rho
      real(8), dimension(*), intent(out) :: rs
      integer, intent(in) :: n
      integer :: k

      !$omp parallel do default(none) private(k) shared(n, rho, rs)
      do k = 1, n
         rs(k) = rho(k) * 2.0d0
      end do
      !$omp end parallel do
   end subroutine scale_1d

   subroutine fill_zero_based(a, n)
      real(8), dimension(0:*), intent(inout) :: a
      integer, intent(in) :: n
      integer :: k

      !$omp parallel do default(none) private(k) shared(n, a)
      do k = 0, n - 1
         if (lbound(a, 1) /= 0) error stop 10
         a(k) = dble(k * 3 + 1)
      end do
      !$omp end parallel do
   end subroutine fill_zero_based

   subroutine fill_var_lbound(a, lb, n)
      integer, intent(in) :: lb, n
      real(8), dimension(lb:*), intent(inout) :: a
      integer :: k

      !$omp parallel do default(none) private(k) shared(lb, n, a)
      do k = lb, lb + n - 1
         if (lbound(a, 1) /= lb) error stop 11
         a(k) = dble(k)
      end do
      !$omp end parallel do
   end subroutine fill_var_lbound

   subroutine fill_2d(mat, m, n)
      integer, intent(in) :: m, n
      real(8), dimension(m, *), intent(inout) :: mat
      integer :: i, j

      !$omp parallel do default(none) private(i, j) shared(m, n, mat)
      do j = 1, n
         if (size(mat, 1) /= m) error stop 12
         if (lbound(mat, 1) /= 1 .or. ubound(mat, 1) /= m) error stop 13
         if (lbound(mat, 2) /= 1) error stop 14
         do i = 1, m
            mat(i, j) = dble(i * 100 + j)
         end do
      end do
      !$omp end parallel do
   end subroutine fill_2d

   subroutine fill_2d_nondefault_lbound(mat, m, n)
      integer, intent(in) :: m, n
      real(8), dimension(-1:m-2, 0:*), intent(inout) :: mat
      integer :: i, j

      !$omp parallel do default(none) private(i, j) shared(m, n, mat)
      do j = 0, n - 1
         if (lbound(mat, 1) /= -1 .or. ubound(mat, 1) /= m - 2) error stop 15
         if (lbound(mat, 2) /= 0) error stop 16
         do i = -1, m - 2
            mat(i, j) = dble(i * 10 + j)
         end do
      end do
      !$omp end parallel do
   end subroutine fill_2d_nondefault_lbound

   subroutine nested_task_1d(x, n)
      integer, intent(in) :: n
      real(8), dimension(*), intent(inout) :: x
      integer :: k

      !$omp parallel shared(x, n)
      !$omp single
      !$omp task shared(x, n) private(k)
      do k = 1, n
         x(k) = x(k) + dble(k)
      end do
      !$omp end task
      !$omp end single
      !$omp end parallel
   end subroutine nested_task_1d

end module openmp_assumed_size_01_mod

program openmp_assumed_size_01
   use openmp_assumed_size_01_mod
   implicit none
   integer, parameter :: n = 10, m = 4
   real(8) :: rho(n), rs(n), a(n), mat(m, n), mat2(m, n)
   integer :: i, j

   do i = 1, n
      rho(i) = dble(i)
   end do
   rs = 0.0d0
   call scale_1d(rho, rs, n)
   do i = 1, n
      if (abs(rs(i) - dble(2 * i)) > 1.0d-12) error stop 1
   end do

   a = 0.0d0
   call fill_zero_based(a, n)
   do i = 1, n
      if (abs(a(i) - dble((i - 1) * 3 + 1)) > 1.0d-12) error stop 2
   end do

   a = 0.0d0
   call fill_var_lbound(a, -3, n)
   do i = 1, n
      if (abs(a(i) - dble(-3 + i - 1)) > 1.0d-12) error stop 3
   end do

   mat = 0.0d0
   call fill_2d(mat, m, n)
   do j = 1, n
      do i = 1, m
         if (abs(mat(i, j) - dble(i * 100 + j)) > 1.0d-12) error stop 4
      end do
   end do

   mat2 = 0.0d0
   call fill_2d_nondefault_lbound(mat2, m, n)
   do j = 1, n
      do i = 1, m
         if (abs(mat2(i, j) - dble((i - 2) * 10 + (j - 1))) > 1.0d-12) error stop 5
      end do
   end do

   a = 1.0d0
   call nested_task_1d(a, n)
   do i = 1, n
      if (abs(a(i) - dble(1 + i)) > 1.0d-12) error stop 6
   end do

   print *, "ok"
end program openmp_assumed_size_01
