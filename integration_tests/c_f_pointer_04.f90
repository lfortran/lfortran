module c_f_pointer_04_mod
  use iso_c_binding
  implicit none

  type :: arr_t
    real, pointer, contiguous :: p(:) => null()
  end type

  type :: dev_t
    real, pointer, contiguous :: d(:) => null()
  end type

  type :: dev_noncontig_t
    real, pointer :: d(:) => null()
  end type

  type :: cptr_holder_t
    type(c_ptr) :: ptr = c_null_ptr
  end type

contains

  subroutine hx_move(arrs, bufs)
    type(arr_t), intent(in) :: arrs(:)
    type(c_ptr), intent(in) :: bufs(2)
    type(dev_t) :: b(2)
    integer :: v
    if (size(arrs) /= 1) error stop "unexpected arrs size"
    do v = 1, 2
      call c_f_pointer(bufs(v), b(v)%d, [1])
    end do
    call move_k(b(1)%d, b(2)%d, bufs)
  end subroutine

  subroutine move_k(b1, b2, expected)
    real, target :: b1(*), b2(*)
    type(c_ptr), intent(in) :: expected(2)
    if (.not. c_associated(c_loc(b1(1)), expected(1))) error stop "b1 address mismatch"
    if (.not. c_associated(c_loc(b2(1)), expected(2))) error stop "b2 address mismatch"
    if (b1(1) /= 1.0 .or. b2(1) /= 2.0) error stop "wrong initial values"
    b1(2) = 99.0
    b2(4) = -7.5
  end subroutine

  subroutine check_explicit_shape(a, expected_val)
    real, intent(inout) :: a(4)
    real, intent(in) :: expected_val
    if (a(1) /= expected_val) error stop "explicit shape mismatch"
    a(3) = expected_val + 10.0
  end subroutine

end module

program c_f_pointer_04
  use iso_c_binding
  use c_f_pointer_04_mod
  implicit none

  real, target :: d1(4), d2(4), d3(4), scalar_val
  type(arr_t) :: arrs(1)
  type(c_ptr) :: bufs(2)
  type(c_ptr), allocatable :: abufs(:)
  type(dev_noncontig_t) :: nc(2)
  type(cptr_holder_t) :: holder
  real, pointer :: p_arr(:), p_scalar

  d1 = [1.0, 1.5, 1.75, 2.5]
  d2 = [2.0, 2.5, 2.75, 3.5]
  d3 = [5.0, 6.0, 7.0, 8.0]
  scalar_val = 42.0

  arrs(1)%p => d1
  bufs(1) = c_loc(d1(1))
  bufs(2) = c_loc(d2(1))

  call hx_move(arrs(1:1), bufs)
  if (d1(2) /= 99.0) error stop "d1(2) not updated"
  if (d2(4) /= -7.5) error stop "d2(4) not updated"

  ! Local array of c_ptr -> non-contiguous pointer component -> explicit-shape dummy
  call c_f_pointer(bufs(1), nc(1)%d, [4])
  call c_f_pointer(bufs(2), nc(2)%d, [4])
  call check_explicit_shape(nc(1)%d, 1.0)
  call check_explicit_shape(nc(2)%d, 2.0)
  if (d1(3) /= 11.0) error stop "d1(3) not updated"
  if (d2(3) /= 12.0) error stop "d2(3) not updated"

  ! Allocatable array of c_ptr -> array pointer and scalar pointer
  allocate(abufs(2))
  abufs(1) = c_loc(d3(1))
  abufs(2) = c_loc(scalar_val)
  call c_f_pointer(abufs(1), p_arr, [4])
  if (.not. c_associated(c_loc(p_arr(1)), abufs(1))) error stop "p_arr address mismatch"
  if (p_arr(2) /= 6.0) error stop "p_arr(2) mismatch"
  p_arr(4) = 88.0
  if (d3(4) /= 88.0) error stop "d3(4) not updated"

  call c_f_pointer(abufs(2), p_scalar)
  if (.not. c_associated(c_loc(p_scalar), abufs(2))) error stop "p_scalar address mismatch"
  if (p_scalar /= 42.0) error stop "p_scalar mismatch"

  ! Struct component c_ptr -> array pointer
  holder%ptr = c_loc(d3(1))
  call c_f_pointer(holder%ptr, p_arr, [4])
  if (.not. c_associated(c_loc(p_arr(1)), holder%ptr)) error stop "holder%ptr address mismatch"
  if (p_arr(1) /= 5.0) error stop "holder%ptr value mismatch"

  print *, "ok"
end program
