! Constant values of derived types that refer to themselves through pointer or
! allocatable components, directly or through other types.
module struct_constant_05_mod
implicit none
type :: a_t
    integer :: k = 1
    type(b_t), pointer :: b => null()
end type
type :: b_t
    integer :: m = 2
    type(a_t), allocatable :: a
    type(c_t), pointer :: c(:) => null()
end type
type :: c_t
    type(a_t), pointer :: a => null()
    type(b_t), allocatable :: b(:)
    integer :: n = 3
end type
type :: node
    integer :: k = 5
    type(node), pointer :: next => null()
end type
type :: box
    type(a_t) :: v(2) = [a_t(4), a_t(5)]
    type(node) :: w(2) = [node(6), node(7)]
end type
end module

program struct_constant_05
use struct_constant_05_mod
implicit none
type(node), parameter :: p = node(3)
type(node), parameter :: q(2) = [node(3), node(4)]
type(box) :: x
type(node) :: y(2)
integer :: i
i = 2
y = q
if (p%k /= 3 .or. q(i)%k /= 4 .or. y(1)%k /= 3) error stop 1
if (associated(y(i)%next)) error stop 2
if (x%v(i)%k /= 5 .or. x%w(1)%k /= 6) error stop 3
if (associated(x%v(1)%b) .or. associated(x%w(i)%next)) error stop 4
call check(1)
call check(2)
contains
    subroutine check(call_number)
        integer, intent(in) :: call_number
        type(node), parameter :: r = node(6)
        type(box), save :: u
        type(box) :: z
        type(node) :: s
        s = r
        if (s%k /= 6 .or. associated(s%next)) error stop 5
        if (z%v(1)%k /= 4 .or. z%w(2)%k /= 7) error stop 6
        if (u%v(2)%k /= 4 + call_number .or. u%w(1)%k /= 6) error stop 7
        if (associated(u%v(2)%b)) error stop 8
        u%v(2)%k = u%v(2)%k + 1
    end subroutine
end program
