module array_op_pointer_component_02_mod
! Array operations whose operands are pointer components, when the pointer
! is associated with the target of the assignment, or when the assignment
! reallocates its target. GFortran gets the former wrong.
implicit none
integer, parameter :: dp = kind(0.d0)

type :: state_t
    real(dp), pointer :: old(:) => null(), new(:) => null()
end type

contains

    ! The target can be reached by the pointer, so the value is evaluated
    ! before any element is assigned
    subroutine overlap(s, t)
        type(state_t), intent(inout) :: s
        real(dp), intent(inout), target :: t(7)
        s%new => t(6:1:-1)
        s%old => t(2:7)
        t(1:6) = s%new + 10*s%old
    end subroutine

    subroutine overlap_whole(s, t)
        type(state_t), intent(inout) :: s
        real(dp), intent(inout), target :: t(6)
        s%new => t(6:1:-1)
        t = s%new + 1
    end subroutine

    ! An allocatable target takes the shape of the value
    subroutine reallocated(s, a)
        type(state_t), intent(in) :: s
        real(dp), allocatable, intent(inout) :: a(:)
        a = 3*s%new - s%old
    end subroutine

end module

program array_op_pointer_component_02
use array_op_pointer_component_02_mod
implicit none
type(state_t) :: s
real(dp), target :: old(6), new(6), t(7)
real(dp) :: t0(7)
real(dp), allocatable :: a(:)
integer :: i

! The pointers are associated with the target of the assignment
t = [(real(i*i, dp), i = 1, 7)]
t0 = t
call overlap(s, t)
do i = 1, 6
    if (abs(t(i) - (t0(7 - i) + 10*t0(i + 1))) > 1e-10_dp) error stop 1
end do
t0 = t
call overlap_whole(s, t(1:6))
do i = 1, 6
    if (abs(t(i) - (t0(7 - i) + 1)) > 1e-10_dp) error stop 2
end do

do i = 1, 6
    old(i) = i
    new(i) = 100*i
end do
s%new => new
s%old => old
allocate(a(2))
call reallocated(s, a)
if (size(a) /= 6) error stop 3
do i = 1, 6
    if (abs(a(i) - 299*i) > 1e-10_dp) error stop 4
end do
end program
