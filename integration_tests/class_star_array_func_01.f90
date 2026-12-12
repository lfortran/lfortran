module class_star_array_func_01_mod
  implicit none

  type, abstract :: wrapper_base
   contains
     procedure(get_iface), deferred :: get
  end type wrapper_base

  abstract interface
     function get_iface(this) result(list)
       import wrapper_base
       class(*), allocatable :: list(:)
       class(wrapper_base), intent(in) :: this
     end function get_iface
  end interface

  type, extends(wrapper_base) :: wrapper_1d
     class(*), allocatable :: items(:)
   contains
     procedure :: get => get_1d
  end type wrapper_1d

  type, extends(wrapper_base) :: wrapper_2d
     class(*), allocatable :: items(:,:)
   contains
     procedure :: get => get_2d
  end type wrapper_2d

contains

  function make_int_list() result(list)
    class(*), allocatable :: list(:)
    allocate(list, source=[10, 20, 30])
  end function make_int_list

  function wrap_1d(items) result(w)
    type(wrapper_1d) :: w
    class(*), intent(in) :: items(:)
    allocate(w%items, source=items)
  end function wrap_1d

  function get_1d(this) result(list)
    class(*), allocatable :: list(:)
    class(wrapper_1d), intent(in) :: this
    allocate(list, source=this%items)
  end function get_1d

  function wrap_2d(items) result(w)
    type(wrapper_2d) :: w
    class(*), intent(in) :: items(:,:)
    allocate(w%items, source=items)
  end function wrap_2d

  function get_2d(this) result(list)
    class(*), allocatable :: list(:)
    class(wrapper_2d), intent(in) :: this
    integer :: i, n
    type(wrapper_1d), allocatable :: rows(:)
    n = size(this%items, 2)
    allocate(rows(n))
    do i = 1, n
       rows(i) = wrap_1d(this%items(:, i))
    end do
    allocate(list, source=rows)
  end function get_2d

  recursive subroutine sum_scalar(val, total)
    class(*), intent(in) :: val
    integer, intent(inout) :: total
    select type (a => val)
    class is (wrapper_base)
       call sum_list(a%get(), total)
    type is (integer)
       total = total + a
    class default
       error stop 99
    end select
  end subroutine sum_scalar

  recursive subroutine sum_list(vals, total)
    class(*), intent(in) :: vals(:)
    integer, intent(inout) :: total
    integer :: i
    do i = 1, size(vals)
       call sum_scalar(vals(i), total)
    end do
  end subroutine sum_list

end module class_star_array_func_01_mod

program class_star_array_func_01
  use class_star_array_func_01_mod
  implicit none
  type(wrapper_1d) :: w1
  type(wrapper_2d) :: w2
  integer :: arr2(2, 2), total

  total = 0
  call sum_list(make_int_list(), total)
  if (total /= 60) error stop 1

  w1 = wrap_1d([1, 2, 3])
  total = 0
  call sum_scalar(w1, total)
  if (total /= 6) error stop 2

  arr2 = reshape([1, 2, 3, 4], [2, 2])
  w2 = wrap_2d(arr2)
  total = 0
  call sum_scalar(w2, total)
  if (total /= 10) error stop 3
end program class_star_array_func_01
