! An element of an array component, taken over an array of a derived type, as
! an item of an array constructor.
module array_constructor_component_item_01_m
    implicit none
    type :: point
        integer :: id
        real :: v(3)
    end type point
    type :: cloud
        integer :: n
        type(point), pointer :: p(:)
    end type cloud
contains
    subroutine flatten(p, first, last, buffer)
        type(point), intent(in) :: p(:)
        integer, intent(in) :: first, last
        real, intent(out) :: buffer(:)
        buffer = [p(first:last)%v(1), p(first:last)%v(2), p(first:last)%v(3)]
    end subroutine flatten
end module array_constructor_component_item_01_m

program array_constructor_component_item_01
    use array_constructor_component_item_01_m
    implicit none
    type(point), target :: a(0:3)
    type(cloud) :: c
    type(point) :: grid(2,2)
    real :: b(6)
    integer :: i, k(8)
    real, allocatable :: r(:)

    do i = 0, 3
        a(i)%id = i
        a(i)%v = [10.0, 20.0, 30.0] + i
    end do

    call flatten(a, 2, 3, b)
    if (any(b /= [11.0, 12.0, 21.0, 22.0, 31.0, 32.0])) error stop 1

    r = [a%v(2), -1.0]
    if (size(r) /= 5) error stop 2
    if (any(r /= [20.0, 21.0, 22.0, 23.0, -1.0])) error stop 3

    r = [1.0, a(3:0:-2)%v(3), a([1, 0])%v(1), a(2)%v(1:2)]
    if (size(r) /= 7) error stop 4
    if (any(r /= [1.0, 33.0, 31.0, 11.0, 10.0, 12.0, 22.0])) error stop 5

    c%n = 3
    c%p => a(1:3)
    i = 3
    r = [c%p%v(i), [c%p(2:)%v(1)]]
    if (size(r) /= 5) error stop 6
    if (any(r /= [31.0, 32.0, 33.0, 12.0, 13.0])) error stop 7

    grid(:,1) = a(0:1)
    grid(:,2) = a(2:3)
    k = [integer :: grid%v(1), grid%v(2)]
    if (any(k /= [10, 11, 12, 13, 20, 21, 22, 23])) error stop 8

    if (abs(sum([a%v(1), a%v(2)]) - 132.0) > 0.0) error stop 9
    r = [(a(i:i+1)%v(2), i = 0, 2, 2)]
    if (size(r) /= 4) error stop 10
    if (any(r /= [20.0, 21.0, 22.0, 23.0])) error stop 11
    print *, b, k
end program array_constructor_component_item_01
