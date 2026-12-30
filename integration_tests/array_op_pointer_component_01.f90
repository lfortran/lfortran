module array_op_pointer_component_01_mod
! Array operations whose operands are components that a pointer can reach,
! assigned to arrays that they cannot overlap
implicit none
integer, parameter :: dp = kind(0.d0)

type :: inner_t
    real(dp), pointer :: p(:) => null()
    integer :: k = 0
end type

type :: state_t
    real(dp), pointer :: old(:) => null(), new(:) => null()
    real(dp), pointer :: m(:,:) => null()
    integer, pointer :: n(:) => null()
    real(dp) :: own(6) = 0
    type(inner_t) :: in(2)
end type

contains

    subroutine blend(this, a, x, s, r)
        class(state_t), intent(in) :: this
        real(dp), intent(in) :: a, x(:)
        real(dp), intent(out) :: s(:), r
        real(dp) :: total(6), elastic(6)
        total = a*this%new + (1 - a)*this%old
        elastic = total - x - this%old
        s = 2*elastic
        r = sum(elastic)
    end subroutine

    subroutine kinds(this, b)
        type(state_t), intent(in) :: this
        real(dp), intent(out) :: b(6)
        logical :: l(6)
        integer :: c(6)
        b = real(this%n, dp)*this%new - this%in(2)%p
        l = this%new > this%old .and. this%n /= 3
        c = merge(this%n, -this%n, l)
        b = b + c
    end subroutine

    elemental real(dp) function twice(x)
        real(dp), intent(in) :: x
        twice = 2*x
    end function

    ! The component designator has a subscript that is not a constant
    subroutine subscripted(this, i, b)
        type(state_t), intent(in) :: this
        integer, intent(in) :: i
        real(dp), intent(out) :: b(6)
        b = twice(this%in(i)%p) + abs(this%in(3-i)%p)
    end subroutine

end module

program array_op_pointer_component_01
use array_op_pointer_component_01_mod
implicit none
type(state_t), target :: s
real(dp), target :: old(6), new(13), m(4,5)
integer, target :: n(6)
real(dp) :: x(6), b(6), r, sect(8), a2(3,2)
integer :: i, j

do i = 1, 6
    old(i) = i
    x(i) = 0.5_dp*i
    n(i) = i
end do
do i = 1, 13
    new(i) = 100*i
end do

! Contiguous targets with the default and with another lower bound
s%old => old
s%new(-2:) => new(1:6)
s%n(0:) => n
allocate(s%in(1)%p(6), s%in(2)%p(5:10))
s%in(1)%p = [(-real(i, dp), i = 1, 6)]
s%in(2)%p = [(1000*real(i, dp), i = 1, 6)]

call blend(s, 0.25_dp, x, b, r)
do i = 1, 6
    if (abs(b(i) - 2*(25*i + 0.75_dp*i - 0.5_dp*i - i)) > 1e-10_dp) error stop 1
end do
if (abs(r - 21*24.25_dp) > 1e-10_dp) error stop 2

! A target that is not contiguous
s%new => new(13:1:-2)
s%new => s%new(1:6)
call blend(s, 1.0_dp, x, b, r)
do i = 1, 6
    if (abs(b(i) - 2*(100*(15 - 2*i) - 1.5_dp*i)) > 1e-10_dp) error stop 3
end do

s%new => new(1:6)
call kinds(s, b)
do i = 1, 6
    j = merge(i, -i, i /= 3)
    if (abs(b(i) - (100*i*i - 1000*i + j)) > 1e-10_dp) error stop 4
end do

call subscripted(s, 2, b)
do i = 1, 6
    if (abs(b(i) - 2001*i) > 1e-10_dp) error stop 5
end do

! A section as the target, and a component of rank two
sect = -1
sect(2:7) = s%new - 2*s%old
do i = 1, 6
    if (abs(sect(i + 1) - 98*i) > 1e-10_dp) error stop 6
end do
if (sect(1) /= -1 .or. sect(8) /= -1) error stop 7
do j = 1, 5
    do i = 1, 4
        m(i,j) = 10*i + j
    end do
end do
s%m => m(4:2:-1,2:4:2)
a2 = 1 + 2*s%m
do j = 1, 2
    do i = 1, 3
        if (abs(a2(i,j) - (1 + 2*(10*(5 - i) + 2*j))) > 1e-10_dp) error stop 8
    end do
end do

! The component is part of a variable with the TARGET attribute
s%own = [(real(i, dp), i = 1, 6)]
b = s%own*2 + s%old
do i = 1, 6
    if (abs(b(i) - 3*i) > 1e-10_dp) error stop 9
end do

deallocate(s%in(1)%p, s%in(2)%p)
end program
