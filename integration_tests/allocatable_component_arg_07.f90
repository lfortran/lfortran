module allocatable_component_arg_07_mod
  implicit none

  type :: item_t
    character(len=8), allocatable :: names(:)
    character(len=5), allocatable :: grid(:,:)
    character(len=8), pointer :: ptr(:) => null()
  end type item_t

  type :: outer_t
    type(item_t) :: inner
  end type outer_t

  type(item_t) :: g_items(2)
  character(len=8), target :: g_target(2) = ['alpha   ', 'beta    ']

contains

  subroutine fill_out(val, expected_len, text)
    character(len=*), allocatable, intent(out) :: val(:)
    integer, intent(in) :: expected_len
    character(len=*), intent(in) :: text
    if (allocated(val)) error stop 1
    if (len(val) /= expected_len) error stop 2
    allocate(val(1))
    if (len(val) /= expected_len) error stop 3
    val(1) = text
  end subroutine fill_out

  subroutine fill_inout(val, expected_len, text)
    character(len=*), allocatable, intent(inout) :: val(:)
    integer, intent(in) :: expected_len
    character(len=*), intent(in) :: text
    if (len(val) /= expected_len) error stop 4
    if (allocated(val)) deallocate(val)
    allocate(val(2))
    val(1) = text
    val(2) = 'second'
  end subroutine fill_inout

  subroutine fill_unspec(val, expected_len)
    character(len=*), allocatable :: val(:)
    integer, intent(in) :: expected_len
    if (len(val) /= expected_len) error stop 5
    allocate(val(1))
    if (len(val) /= expected_len) error stop 6
    val(1) = 'unspec'
  end subroutine fill_unspec

  subroutine check_in(val, expected_len, expect_alloc)
    character(len=*), allocatable, intent(in) :: val(:)
    integer, intent(in) :: expected_len
    logical, intent(in) :: expect_alloc
    if (allocated(val) .neqv. expect_alloc) error stop 7
    if (len(val) /= expected_len) error stop 8
  end subroutine check_in

  subroutine check_outer_in(arr)
    type(item_t), intent(in) :: arr(:)
    call check_in(arr(2)%names, 8, .false.)
  end subroutine check_outer_in

  integer function query_len(val)
    character(len=*), allocatable, intent(in) :: val(:)
    query_len = len(val)
  end function query_len

  subroutine reset_and_fill(x)
    type(item_t), intent(out) :: x
    call fill_out(x%names, 8, 'reset')
  end subroutine reset_and_fill

  subroutine fill_grid(val, expected_len)
    character(len=*), allocatable, intent(out) :: val(:,:)
    integer, intent(in) :: expected_len
    if (len(val) /= expected_len) error stop 9
    allocate(val(2, 2))
    val = 'abcde'
  end subroutine fill_grid

  subroutine check_ptr_in(val, expected_len, expect_assoc)
    character(len=*), pointer, intent(in) :: val(:)
    integer, intent(in) :: expected_len
    logical, intent(in) :: expect_assoc
    if (associated(val) .neqv. expect_assoc) error stop 29
    if (len(val) /= expected_len) error stop 30
  end subroutine check_ptr_in

  subroutine alloc_ptr_out(val, expected_len)
    character(len=*), pointer, intent(out) :: val(:)
    integer, intent(in) :: expected_len
    if (len(val) /= expected_len) error stop 31
    allocate(val(1))
    val(1) = 'ptrval  '
  end subroutine alloc_ptr_out

  function get_target_ptr() result(res)
    character(len=8), pointer :: res(:)
    res => g_target
  end function get_target_ptr

  subroutine check_ar_in(val, expected_len, expected_rank)
    character(len=*), allocatable, intent(in) :: val(..)
    integer, intent(in) :: expected_len, expected_rank
    if (allocated(val)) error stop 32
    if (len(val) /= expected_len) error stop 33
    if (rank(val) /= expected_rank) error stop 34
  end subroutine check_ar_in

  subroutine check_opt_in(val)
    character(len=*), allocatable, intent(in), optional :: val(:)
    if (present(val)) then
      if (len(val) /= 8) error stop 35
    end if
  end subroutine check_opt_in

end module allocatable_component_arg_07_mod

program allocatable_component_arg_07
  use allocatable_component_arg_07_mod
  implicit none

  type(item_t) :: s, v(2)
  type(item_t), allocatable :: av(:)
  type(outer_t) :: o(2)
  character(len=8), pointer :: lp(:) => null()

  ! 1. Scalar derived type and fixed-size derived-type array element
  call check_in(s%names, 8, .false.)
  call check_in(v(1)%names, 8, .false.)
  call check_outer_in(v)
  if (allocated(v(1)%names)) error stop 10
  if (allocated(v(2)%names)) error stop 11
  if (query_len(v(1)%names) /= 8) error stop 12

  call fill_out(s%names, 8, 'velocity')
  call fill_out(v(1)%names, 8, 'velocity')
  if (.not. allocated(s%names) .or. s%names(1) /= 'velocity') error stop 13
  if (.not. allocated(v(1)%names) .or. v(1)%names(1) /= 'velocity') error stop 14
  if (len(v(1)%names) /= 8) error stop 15
  if (allocated(v(2)%names)) error stop 16

  ! Re-calling intent(out) on an already allocated component
  call fill_out(v(1)%names, 8, 'pressure')
  if (v(1)%names(1) /= 'pressure') error stop 17

  ! 2. intent(inout) and unspecified intent
  call fill_inout(v(1)%names, 8, 'density')
  if (size(v(1)%names) /= 2 .or. v(1)%names(1) /= 'density ' .or. v(1)%names(2) /= 'second  ') error stop 18

  call fill_unspec(v(2)%names, 8)
  if (.not. allocated(v(2)%names) .or. v(2)%names(1) /= 'unspec  ') error stop 19

  ! 3. Allocatable array of derived types
  allocate(av(2))
  call check_in(av(1)%names, 8, .false.)
  call fill_out(av(1)%names, 8, 'allocarr')
  if (.not. allocated(av(1)%names) .or. av(1)%names(1) /= 'allocarr') error stop 20
  if (allocated(av(2)%names)) error stop 21

  ! 4. Nested derived type inside an array
  call fill_out(o(1)%inner%names, 8, 'nested')
  if (.not. allocated(o(1)%inner%names) .or. o(1)%inner%names(1) /= 'nested  ') error stop 22
  if (allocated(o(2)%inner%names)) error stop 23

  ! 5. intent(out) derived-type dummy forwarding its component
  call reset_and_fill(av(2))
  if (.not. allocated(av(2)%names) .or. av(2)%names(1) /= 'reset   ') error stop 24

  ! 6. Module/global array of derived types
  call fill_out(g_items(1)%names, 8, 'global')
  if (.not. allocated(g_items(1)%names) .or. g_items(1)%names(1) /= 'global  ') error stop 25
  if (allocated(g_items(2)%names)) error stop 26

  ! 7. Rank-2 allocatable character array component
  call fill_grid(v(1)%grid, 5)
  if (.not. allocated(v(1)%grid) .or. len(v(1)%grid) /= 5) error stop 27
  if (any(v(1)%grid /= 'abcde')) error stop 28

  ! 8. Pointer components, disassociated pointers, and non-slot actuals
  call check_ptr_in(v(1)%ptr, 8, .false.)
  call check_ptr_in(g_items(2)%ptr, 8, .false.)
  call check_ptr_in(lp, 8, .false.)
  call check_ptr_in(null(lp), 8, .false.)
  call check_ptr_in(get_target_ptr(), 8, .true.)
  call alloc_ptr_out(v(1)%ptr, 8)
  if (.not. associated(v(1)%ptr) .or. v(1)%ptr(1) /= 'ptrval  ') error stop 36
  deallocate(v(1)%ptr)
  call check_ptr_in(v(1)%ptr, 8, .false.)

  ! 9. Assumed-rank and optional dummies
  call check_ar_in(v(2)%grid, 5, 2)
  call check_ar_in(av(2)%grid, 5, 2)
  call check_opt_in()
  call check_opt_in(av(2)%names)

  print *, "PASS"
end program allocatable_component_arg_07
