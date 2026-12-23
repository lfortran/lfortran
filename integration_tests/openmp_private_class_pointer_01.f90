module openmp_private_class_pointer_01_mod
   implicit none
   type :: elem_t
      real :: x = 0.0
   end type elem_t

   type, extends(elem_t) :: sub_elem_t
      integer :: tag = 0
   end type sub_elem_t
contains
   subroutine scale_elems(elems)
      type(elem_t), target, intent(inout) :: elems(:)
      class(elem_t), pointer :: e
      integer :: i
!$omp parallel do private(e, i) shared(elems)
      do i = 1, size(elems)
         e => elems(i)
         e%x = real(2 * i)
      end do
!$omp end parallel do
   end subroutine scale_elems

   subroutine test_firstprivate(is_omp)
      logical, intent(in) :: is_omp
      type(elem_t), target :: base_obj
      type(sub_elem_t), target :: sub_obj
      class(elem_t), pointer :: e
      integer :: ok_count

      base_obj%x = 10.0
      sub_obj%x = 25.0
      sub_obj%tag = 77
      e => sub_obj
      ok_count = 0

!$omp parallel firstprivate(e) shared(base_obj, ok_count) num_threads(4)
      if (.not. associated(e)) error stop 10
      if (e%x /= 25.0) error stop 11
      select type (e)
      type is (sub_elem_t)
         if (e%tag /= 77) error stop 12
      class default
         error stop 13
      end select
      ! Re-associating each thread's private pointer must not corrupt
      ! other threads or the outer pointer's wrapper.
      e => base_obj
      if (e%x /= 10.0) error stop 14
!$omp atomic
      ok_count = ok_count + 1
!$omp end parallel

      if (ok_count < 1) error stop 15
      if (is_omp) then
         if (.not. associated(e)) error stop 16
         if (e%x /= 25.0) error stop 17
         select type (e)
         type is (sub_elem_t)
            if (e%tag /= 77) error stop 18
         class default
            error stop 19
         end select
      end if

      ! Disassociated firstprivate polymorphic pointer
      nullify(e)
!$omp parallel firstprivate(e) shared(base_obj) num_threads(4)
      if (associated(e)) error stop 20
      e => base_obj
      if (e%x /= 10.0) error stop 21
!$omp end parallel
      if (is_omp .and. associated(e)) error stop 22
   end subroutine test_firstprivate

   subroutine test_private_preserves_outer(is_omp)
      logical, intent(in) :: is_omp
      type(elem_t), target :: a, b
      class(elem_t), pointer :: e

      a%x = 3.0
      b%x = 9.0
      e => a

!$omp parallel private(e) shared(b) num_threads(4)
      e => b
      if (e%x /= 9.0) error stop 30
!$omp end parallel

      if (is_omp) then
         if (.not. associated(e)) error stop 31
         if (e%x /= 3.0) error stop 32
      end if
   end subroutine test_private_preserves_outer
end module openmp_private_class_pointer_01_mod

program openmp_private_class_pointer_01
   use openmp_private_class_pointer_01_mod
   implicit none
   type :: local_t
      integer :: v
   end type local_t

   type(elem_t), target :: elems(16)
   type(local_t), target :: lt
   class(local_t), pointer :: lp
   integer, target :: iv, jv
   class(*), pointer :: up
   integer :: i
   logical :: is_omp

   is_omp = .false.
!$ is_omp = .true.

   ! 1. Module derived type in parallel do private(e, i)
   call scale_elems(elems)
   do i = 1, 16
      if (elems(i)%x /= real(2 * i)) error stop 1
   end do

   ! 2. Program-local derived type polymorphic pointer in private(lp)
   lt%v = 42
!$omp parallel private(lp) shared(lt) num_threads(4)
   lp => lt
   if (lp%v /= 42) error stop 2
!$omp end parallel

   ! 3. Firstprivate polymorphic pointer (associated with extended type & disassociated)
   call test_firstprivate(is_omp)

   ! 4. Explicit private polymorphic pointer does not corrupt outer association
   call test_private_preserves_outer(is_omp)

   ! 5. Unlimited polymorphic pointer in private and firstprivate
   iv = 123
   jv = 456
   up => iv
!$omp parallel private(up) shared(jv) num_threads(4)
   up => jv
   select type (up)
   type is (integer)
      if (up /= 456) error stop 40
   class default
      error stop 41
   end select
!$omp end parallel
   if (is_omp) then
      select type (up)
      type is (integer)
         if (up /= 123) error stop 42
      class default
         error stop 43
      end select
   end if

   up => iv
!$omp parallel firstprivate(up) shared(jv) num_threads(4)
   select type (up)
   type is (integer)
      if (up /= 123) error stop 44
   class default
      error stop 45
   end select
   up => jv
   select type (up)
   type is (integer)
      if (up /= 456) error stop 46
   class default
      error stop 47
   end select
!$omp end parallel
   if (is_omp) then
      select type (up)
      type is (integer)
         if (up /= 123) error stop 48
      class default
         error stop 49
      end select
   end if
end program openmp_private_class_pointer_01
