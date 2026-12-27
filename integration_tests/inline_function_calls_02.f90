module inline_function_calls_02_mod
  ! With --fast, a function called inside an expression is inlined. A dummy
  ! argument without INTENT is still the variable of the caller, but the
  ! value of `(x)`, and a VALUE dummy argument is a copy.
  use iso_c_binding, only: c_ptr, c_null_ptr, c_loc, c_associated
  implicit none
contains
  integer function next(seed)
    integer :: seed
    seed = seed + 1
    next = 10*seed
  end function
  integer function add(a, b)
    integer :: a, b
    a = a + 1
    add = a + b
  end function
  integer function next_value(seed)
    integer, value :: seed
    seed = seed + 1
    next_value = 10*seed
  end function
  logical function toggle(l)
    logical :: l
    l = .not. l
    toggle = l
  end function
  real function square(x)
    real :: x
    square = x*x
  end function
  logical function is_set(p)
    type(c_ptr) :: p
    is_set = c_associated(p)
  end function
  logical function clear(p)
    type(c_ptr), intent(inout) :: p
    clear = c_associated(p)
    p = c_null_ptr
  end function
end module

program inline_function_calls_02
  use inline_function_calls_02_mod
  implicit none
  integer :: s, k, r, a(3)
  logical :: l
  real :: x
  integer, target :: i
  type(c_ptr) :: p
  s = 1
  r = next(s)
  if (r /= 20 .or. s /= 2) error stop 1
  do k = 1, 3
    r = next(s)
  end do
  if (r /= 50 .or. s /= 5) error stop 2
  a = [1, 2, 3]
  r = next(a(2))
  if (r /= 30 .or. any(a /= [1, 3, 3])) error stop 3
  r = add(s, (s))
  if (r /= 11 .or. s /= 6) error stop 4
  r = add(s, 3)
  if (r /= 10 .or. s /= 7) error stop 5
  r = next_value(s)
  if (r /= 80 .or. s /= 7) error stop 6
  l = .true.
  if (toggle(l)) error stop 7
  if (l) error stop 8
  x = 2
  r = nint(square(x) + square(3.0) + square(x + 1))
  if (r /= 22) error stop 9
  p = c_null_ptr
  if (is_set(p) .or. clear(p)) error stop 10
  p = c_loc(i)
  if (.not. is_set(p)) error stop 11
  if (.not. clear(p)) error stop 12
  if (c_associated(p)) error stop 13
end program
