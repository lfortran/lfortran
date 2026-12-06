! A pointer to one element of an array component across an array of
! derived type, as in `mid => table%cells(2)`, is a strided view of
! the base array.
module pointer_component_element_01_mod
implicit none
type :: row
    integer :: id
    real :: cells(3)
end type
type :: grid_row
    integer(8) :: id
    integer :: m(0:2, 2)
    complex :: z(2)
end type
contains
    subroutine add_one_to_middle(t)
        type(row), target, intent(inout) :: t(:)
        real, pointer :: mid(:)
        mid => t%cells(2)
        if (size(mid) /= size(t)) error stop 20
        mid = mid + 1.0
    end subroutine
end module

program pointer_component_element_01
use pointer_component_element_01_mod
implicit none
type(row), target :: table(4)
type(row), allocatable, target :: dyn(:)
type(grid_row), target :: grid(3)
real, pointer :: mid(:)
integer, pointer :: col(:)
complex, pointer :: zc(:)
integer :: k, i, j

do k = 1, 4
    table(k) = row(k, [real(k), 10.0*k, 100.0*k])
end do
mid => table%cells(2)
if (size(mid) /= 4) error stop 1
if (lbound(mid, 1) /= 1) error stop 2
if (any(mid /= [10.0, 20.0, 30.0, 40.0])) error stop 3
mid(3) = -3.0
if (table(3)%cells(2) /= -3.0) error stop 4
if (table(3)%cells(1) /= 3.0 .or. table(3)%cells(3) /= 300.0) error stop 5

call add_one_to_middle(table)
if (any(table%cells(2) /= [11.0, 21.0, -2.0, 41.0])) error stop 6

allocate(dyn(-1:2))
do k = -1, 2
    dyn(k) = row(k, [real(k), 10.0*k, 100.0*k])
end do
mid => dyn%cells(3)
if (size(mid) /= 4) error stop 7
if (any(mid /= [-100.0, 0.0, 100.0, 200.0])) error stop 8

do k = 1, 3
    grid(k)%id = k
    do j = 1, 2
        do i = 0, 2
            grid(k)%m(i, j) = 100*k + 10*i + j
        end do
    end do
    grid(k)%z = [cmplx(k, 0), cmplx(0, k)]
end do
i = 1
col => grid%m(i, 2)
if (size(col) /= 3) error stop 9
if (any(col /= [112, 212, 312])) error stop 10
col => grid%m(2, 1)
if (any(col /= [121, 221, 321])) error stop 11
zc => grid%z(2)
if (any(zc /= [cmplx(0, 1), cmplx(0, 2), cmplx(0, 3)])) error stop 12

block
    real, pointer :: first(:)
    first => table%cells(1)
    if (any(first /= [1.0, 2.0, 3.0, 4.0])) error stop 13
end block

print *, "OK"
end program
