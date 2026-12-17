module select_rank_58_m
implicit none
type :: t
    integer :: i = 0
end type
type :: holder
    real, pointer :: p(:, :, :) => null()
end type
real(8), allocatable :: q1(:), q2(:, :), qa(:, :)
type(t), allocatable :: tq(:, :)
integer, allocatable, save :: iq(:, :, :)
type(holder), save :: hinit = holder(null())
type(holder) :: hdef
contains
    subroutine alloc(a, r)
    real(8), allocatable, intent(inout) :: a(..)
    integer, intent(out) :: r
    r = rank(a)
    select rank (a)
    rank (1)
        allocate(a(3))
        a = 1
    rank (2)
        if (.not. allocated(a)) allocate(a(2, 4))
        a = 2
    rank default
        r = -1
    end select
    end subroutine

    integer function rank_t(a) result(r)
    type(t), allocatable, intent(inout) :: a(..)
    r = rank(a)
    end function

    integer function rank_i(a) result(r)
    integer, allocatable, intent(inout) :: a(..)
    select rank (a)
    rank (3)
        r = 3
    rank default
        r = -1
    end select
    end function

    integer function rank_p(a) result(r)
    real, pointer, intent(inout) :: a(..)
    if (associated(a)) error stop
    select rank (a)
    rank (3)
        r = rank(a)
    rank default
        r = -1
    end select
    end function
end module

program select_rank_58
use select_rank_58_m
implicit none
real(8), allocatable :: l2(:, :)
integer :: r

call alloc(q1, r)
if (r /= 1) error stop
if (.not. allocated(q1)) error stop
if (size(q1) /= 3) error stop
if (any(q1 /= 1)) error stop

call alloc(q2, r)
if (r /= 2) error stop
if (.not. allocated(q2)) error stop
if (any(shape(q2) /= [2, 4])) error stop
if (any(q2 /= 2)) error stop

allocate(qa(5, 6))
call alloc(qa, r)
if (r /= 2) error stop
if (any(shape(qa) /= [5, 6])) error stop
if (any(qa /= 2)) error stop

call alloc(l2, r)
if (r /= 2) error stop
if (any(shape(l2) /= [2, 4])) error stop

if (rank_t(tq) /= 2) error stop
if (rank_i(iq) /= 3) error stop
if (rank_p(hinit%p) /= 3) error stop
if (rank_p(hdef%p) /= 3) error stop
print *, "ok"
end program
