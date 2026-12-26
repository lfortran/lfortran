module type_bound_allocatable_dummy_01_m
! A local allocatable array that is passed to an allocatable dummy argument of
! a type-bound procedure can be moved to an object that outlives the caller,
! so with --fast it must not get its storage on the stack of the caller.
implicit none
type :: op
    real, allocatable :: d(:)
contains
    procedure :: set => op_set
    procedure :: take => op_take
    procedure, pass(this) :: take_last => op_take_last
    procedure, nopass :: take_nopass => op_take_nopass
end type
contains

subroutine op_set(this, a, mv)
    class(op), intent(inout) :: this
    real, optional, intent(in) :: a(:)
    real, optional, allocatable, intent(inout) :: mv(:)
    if (present(mv)) then
        call move_alloc(mv, this%d)
    else if (present(a)) then
        allocate(this%d(size(a)))
        this%d(:) = a
    end if
end subroutine

subroutine op_take(this, mv, n)
    class(op), intent(inout) :: this
    real, allocatable, intent(inout) :: mv(:)
    integer, intent(in) :: n
    if (n > 0) call move_alloc(mv, this%d)
end subroutine

subroutine op_take_last(mv, n, this)
    real, allocatable, intent(inout) :: mv(:)
    integer, intent(in) :: n
    class(op), intent(inout) :: this
    if (n > 0) call move_alloc(mv, this%d)
end subroutine

subroutine op_take_nopass(mv, n, d)
    real, allocatable, intent(inout) :: mv(:)
    integer, intent(in) :: n
    real, allocatable, intent(inout) :: d(:)
    if (n > 0) call move_alloc(mv, d)
end subroutine

end module

module type_bound_allocatable_dummy_01_u
use type_bound_allocatable_dummy_01_m
implicit none
contains

subroutine fill(k, o, n)
    integer, intent(in) :: k, n
    class(op), intent(inout) :: o
    select case (k)
    case (1)
        call fill_optional(o, n)
    case (2)
        call fill_take(o, n)
    case (3)
        call fill_take_last(o, n)
    case (4)
        call fill_nopass(o, n)
    end select
end subroutine

subroutine fill_optional(o, n)
    class(op), intent(inout) :: o
    integer, intent(in) :: n
    real, allocatable :: w(:)
    allocate(w(n))
    w = 1
    call o%set(mv=w)
    if (allocated(w)) deallocate(w)
end subroutine

subroutine fill_take(o, n)
    class(op), intent(inout) :: o
    integer, intent(in) :: n
    real, allocatable :: w(:)
    allocate(w(n))
    w = 2
    call o%take(w, n)
end subroutine

subroutine fill_take_last(o, n)
    class(op), intent(inout) :: o
    integer, intent(in) :: n
    real, allocatable :: w(:)
    allocate(w(n))
    w = 3
    call o%take_last(w, n)
end subroutine

subroutine fill_nopass(o, n)
    class(op), intent(inout) :: o
    integer, intent(in) :: n
    real, allocatable :: w(:)
    allocate(w(n))
    w = 4
    call o%take_nopass(w, n, o%d)
end subroutine

! Overwrites the stack below the caller
recursive integer function use_stack(level) result(r)
    integer, intent(in) :: level
    integer :: a(500), i
    do i = 1, size(a)
        a(i) = -level - i
    end do
    r = 0
    if (level > 0) r = use_stack(level - 1)
    r = r + a(mod(level, 500) + 1)
end function

end module

program type_bound_allocatable_dummy_01
use type_bound_allocatable_dummy_01_m
use type_bound_allocatable_dummy_01_u
implicit none
type(op) :: o
integer :: k
do k = 1, 4
    call fill(k, o, 5)
    if (use_stack(20) == 0) error stop
    print *, o%d
    if (size(o%d) /= 5) error stop
    if (any(abs(o%d - k) > 1e-6)) error stop
    deallocate(o%d)
end do
end program
