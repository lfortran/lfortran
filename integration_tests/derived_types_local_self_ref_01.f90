module derived_types_local_self_ref_01_mod
  implicit none
contains
  subroutine caller(id1, next_id1, id2, next_id2)
    integer, intent(out) :: id1, next_id1, id2, next_id2
    integer :: a(4)
    a = [10, 20, 30, 40]
    call outer(a, id1, next_id1)
    call outer(a(1:4:2), id2, next_id2)
  end subroutine

  subroutine outer(arr, out_id, out_next_id)
    integer, intent(in) :: arr(:)
    integer, intent(out) :: out_id, out_next_id
    type :: node_t
      integer :: id
      type(node_t), pointer :: next => null()
    end type
    type(node_t), pointer :: head
    allocate(head)
    head%id = arr(1)
    call insert(head)
    out_id = head%id
    out_next_id = head%next%id
    call dealloc(head)
    if (associated(head%next)) error stop 1
    deallocate(head)
  contains
    subroutine insert(p)
      type(node_t), pointer :: p
      allocate(p%next)
      p%next%id = size(arr)
    end subroutine
    recursive subroutine dealloc(p)
      type(node_t), pointer :: p
      if (associated(p%next)) then
        call dealloc(p%next)
        deallocate(p%next)
      end if
    end subroutine
  end subroutine
end module

program derived_types_local_self_ref_01
  use derived_types_local_self_ref_01_mod, only: caller
  implicit none
  integer :: id1, next_id1, id2, next_id2
  call caller(id1, next_id1, id2, next_id2)
  if (id1 /= 10) error stop 2
  if (next_id1 /= 4) error stop 3
  if (id2 /= 10) error stop 4
  if (next_id2 /= 2) error stop 5
end program
