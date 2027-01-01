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

   subroutine test_task_firstprivate(is_omp)
      logical, intent(in) :: is_omp
      type(elem_t), target :: elems(8)
      type(sub_elem_t), target :: sub_obj
      class(elem_t), pointer :: e
      integer, target :: vals(4)
      class(*), pointer :: up
      real :: results(8), sub_res
      integer :: up_results(4), sub_tag, priv_ok, i
      logical :: null_seen, up_null_seen

      do i = 1, 8
         elems(i)%x = real(i * 10)
      end do
      do i = 1, 4
         vals(i) = i * 100
      end do
      sub_obj%x = 99.0
      sub_obj%tag = 777
      results = -1.0
      up_results = -1
      sub_res = -1.0
      sub_tag = -1
      priv_ok = 0
      null_seen = .false.
      up_null_seen = .false.

!$omp parallel private(e, up, i) shared(elems, sub_obj, vals, results, up_results, sub_res, sub_tag, priv_ok, null_seen, up_null_seen) num_threads(4)
!$omp single
      ! 1. Parent re-associates e on every loop iteration before tasks run.
      do i = 1, 8
         e => elems(i)
!$omp task firstprivate(e, i) shared(results)
         if (.not. associated(e)) error stop 50
         results(i) = e%x
!$omp end task
      end do

      ! 2. Parent nullifies e before taskwait (must not use-after-free).
      e => sub_obj
!$omp task firstprivate(e) shared(sub_res, sub_tag, elems)
      if (.not. associated(e)) error stop 51
      sub_res = e%x
      select type (e)
      type is (sub_elem_t)
         sub_tag = e%tag
      class default
         error stop 52
      end select
      e => elems(1)
      if (e%x /= 10.0) error stop 53
!$omp end task
      nullify(e)

      ! 3. Disassociated firstprivate pointer; parent re-associates before taskwait.
!$omp task firstprivate(e) shared(null_seen, elems)
      if (associated(e)) error stop 54
      null_seen = .true.
      e => elems(2)
      if (e%x /= 20.0) error stop 55
!$omp end task
      e => sub_obj

      ! 4. Explicit private polymorphic pointer in a task.
!$omp task private(e) shared(elems, priv_ok)
      e => elems(3)
      if (e%x /= 30.0) error stop 56
!$omp atomic
      priv_ok = priv_ok + 1
!$omp end task

      ! 5. Unlimited polymorphic pointer in deferred tasks (re-association + nullify).
      do i = 1, 4
         up => vals(i)
!$omp task firstprivate(up, i) shared(up_results)
         if (.not. associated(up)) error stop 57
         select type (up)
         type is (integer)
            up_results(i) = up
         class default
            error stop 58
         end select
!$omp end task
      end do
      nullify(up)
!$omp task firstprivate(up) shared(up_null_seen, vals)
      if (associated(up)) error stop 59
      up_null_seen = .true.
      up => vals(1)
!$omp end task
      up => vals(4)

!$omp taskwait
      if (is_omp) then
         if (.not. associated(e)) error stop 60
         if (e%x /= 99.0) error stop 61
         select type (e)
         type is (sub_elem_t)
            if (e%tag /= 777) error stop 62
         class default
            error stop 63
         end select
         if (.not. associated(up)) error stop 64
         select type (up)
         type is (integer)
            if (up /= 400) error stop 65
         class default
            error stop 66
         end select
      end if
!$omp end single
!$omp end parallel

      do i = 1, 8
         if (results(i) /= real(i * 10)) error stop 67
      end do
      if (sub_res /= 99.0 .or. sub_tag /= 777) error stop 68
      if (.not. null_seen) error stop 69
      if (priv_ok /= 1) error stop 70
      do i = 1, 4
         if (up_results(i) /= i * 100) error stop 71
      end do
      if (.not. up_null_seen) error stop 72
   end subroutine test_task_firstprivate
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

   ! 6. Deferred OpenMP task firstprivate/private polymorphic pointers
   call test_task_firstprivate(is_omp)
end program openmp_private_class_pointer_01
