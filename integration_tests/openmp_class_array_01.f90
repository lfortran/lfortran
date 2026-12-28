module openmp_class_array_01_mod
   implicit none

   type :: t
      real, allocatable :: x(:)
   contains
      procedure :: factor => t_factor
   end type

   type, extends(t) :: t2
      integer :: extra = 0
      real :: mult = 2.0
   contains
      procedure :: factor => t2_factor
   end type

contains

   real function t_factor(self)
      class(t), intent(in) :: self
      t_factor = 1.0
   end function

   real function t2_factor(self)
      class(t2), intent(in) :: self
      t2_factor = self%mult
   end function

   subroutine add(a, n)
      class(t), intent(inout) :: a(:)
      integer, intent(in) :: n
      integer :: i
      !$omp parallel do shared(a, n) private(i)
      do i = 1, n
         a(2)%x(i) = a(2)%x(i) + i * a(2)%factor()
      end do
      !$omp end parallel do
   end subroutine

   subroutine add_optional(a, n)
      class(t), intent(inout), optional :: a(:)
      integer, intent(in) :: n
      integer :: i
      !$omp parallel do shared(a, n) private(i)
      do i = 1, n
         if (present(a)) then
            a(1)%x(i) = a(1)%x(i) + 1.0
         end if
      end do
      !$omp end parallel do
   end subroutine

   subroutine add_nested(a, n)
      class(t), intent(inout) :: a(:)
      integer, intent(in) :: n
      integer :: i
      !$omp parallel shared(a, n)
      !$omp single
      !$omp parallel do shared(a, n) private(i)
      do i = 1, n
         a(2)%x(i) = a(2)%x(i) + i
      end do
      !$omp end parallel do
      !$omp end single
      !$omp end parallel
   end subroutine

   subroutine add_task(a, n)
      class(t), intent(inout) :: a(:)
      integer, intent(in) :: n
      integer :: i
      !$omp parallel shared(a, n)
      !$omp single
      !$omp task shared(a) firstprivate(n) private(i)
      do i = 1, n
         a(2)%x(i) = a(2)%x(i) + i
      end do
      !$omp end task
      !$omp taskwait
      !$omp end single
      !$omp end parallel
   end subroutine

end module

program openmp_class_array_01
   use openmp_class_array_01_mod
   implicit none

   type :: local_t
      real, allocatable :: x(:)
   end type

   type(t) :: a(2)
   type(t2) :: b(4)
   type(t), target :: c(2)
   class(t), pointer :: p(:)
   type(local_t) :: loc_a(2)
   integer :: i, k

   ! 1. Base type assumed-shape class dummy
   allocate(a(1)%x(100), a(2)%x(100))
   a(1)%x = 0.0
   a(2)%x = 0.0
   call add(a, 100)
   if (sum(a(1)%x) /= 0.0 .or. sum(a(2)%x) /= 5050.0) error stop 1

   ! 2. Extended type with polymorphic dispatch inside parallel do
   do k = 1, 4
      allocate(b(k)%x(100))
      b(k)%x = 0.0
      b(k)%extra = k * 10
      b(k)%mult = 3.0
   end do
   call add(b, 100)
   if (sum(b(1)%x) /= 0.0 .or. sum(b(2)%x) /= 15150.0) error stop 2

   ! 3. Non-contiguous strided slice of extended type
   b(1)%x = 0.0
   b(3)%x = 0.0
   call add(b(1:4:2), 100)
   if (sum(b(1)%x) /= 0.0 .or. sum(b(3)%x) /= 15150.0) error stop 3

   ! 4. Optional class array dummy (present and absent)
   a(1)%x = 0.0
   call add_optional(a, 100)
   if (sum(a(1)%x) /= 100.0) error stop 4
   call add_optional(n=100)

   ! 5. Shared polymorphic array pointer
   allocate(c(1)%x(100), c(2)%x(100))
   c(1)%x = 0.0
   c(2)%x = 0.0
   p => c
   !$omp parallel do shared(p) private(i)
   do i = 1, 100
      p(2)%x(i) = p(2)%x(i) + i
   end do
   !$omp end parallel do
   if (sum(c(1)%x) /= 0.0 .or. sum(c(2)%x) /= 5050.0) error stop 5

   ! 6. Nested OpenMP parallel regions
   a(1)%x = 0.0
   a(2)%x = 0.0
   call add_nested(a, 100)
   if (sum(a(1)%x) /= 0.0 .or. sum(a(2)%x) /= 5050.0) error stop 6

   ! 7. OpenMP task sharing class array dummy
   a(1)%x = 0.0
   a(2)%x = 0.0
   call add_task(a, 100)
   if (sum(a(1)%x) /= 0.0 .or. sum(a(2)%x) /= 5050.0) error stop 7

   ! 8. Local derived type class array dummy (CPtr fallback path)
   allocate(loc_a(1)%x(100), loc_a(2)%x(100))
   loc_a(1)%x = 0.0
   loc_a(2)%x = 0.0
   call add_local(loc_a, 100)
   if (sum(loc_a(1)%x) /= 0.0 .or. sum(loc_a(2)%x) /= 5050.0) error stop 8

   print *, "ok"
contains

   subroutine add_local(arr, n)
      class(local_t), intent(inout) :: arr(:)
      integer, intent(in) :: n
      integer :: j
      !$omp parallel do shared(arr, n) private(j)
      do j = 1, n
         arr(2)%x(j) = arr(2)%x(j) + j
      end do
      !$omp end parallel do
   end subroutine

end program
