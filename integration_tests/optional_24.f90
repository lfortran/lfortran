module optional_24_mod
  implicit none

  type :: box_t
    integer :: val = 0
  end type box_t

contains

  subroutine kpoint_read(x, process_k_cell)
    integer, intent(inout) :: x
    interface
      subroutine my_sub(a)
        integer, intent(inout) :: a
      end subroutine my_sub
    end interface
    procedure(my_sub), optional :: process_k_cell

    if (present(process_k_cell)) then
      call process_k_cell(x)
    else
      x = x + 1
    end if
  end subroutine kpoint_read

  subroutine apply_box(b, fn)
    type(box_t), intent(inout) :: b
    interface
      function box_fn(x) result(res)
        import :: box_t
        type(box_t), intent(in) :: x
        integer :: res
      end function box_fn
    end interface
    procedure(box_fn), optional :: fn

    if (present(fn)) then
      b%val = fn(b)
    else
      b%val = b%val + 2
    end if
  end subroutine apply_box

end module optional_24_mod

program optional_24
  use optional_24_mod
  implicit none
  integer :: x
  type(box_t) :: b

  x = 10
  call kpoint_read(x)
  if (x /= 11) error stop 1

  call kpoint_read(x)
  if (x /= 12) error stop 2

  call kpoint_read(x, add_ten)
  if (x /= 22) error stop 3

  b%val = 5
  call apply_box(b)
  if (b%val /= 7) error stop 4

  call apply_box(b, double_box)
  if (b%val /= 14) error stop 5

contains

  subroutine add_ten(a)
    integer, intent(inout) :: a
    a = a + 10
  end subroutine add_ten

  function double_box(x) result(res)
    type(box_t), intent(in) :: x
    integer :: res
    res = 2 * x%val
  end function double_box

end program optional_24
