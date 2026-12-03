! A pointer to a component of a section of an array of derived type,
! as in `p => x(2:3)%a` or `mid => table(:)%cells(2)`, is a strided view
! of the section.
module pointer_component_section_01_mod
implicit none
type :: row
    integer :: id
    real(8) :: x
    real :: cells(3)
end type
contains
    subroutine tail_ids(t, total)
        type(row), target, intent(in) :: t(:)
        integer, intent(out) :: total
        integer, pointer :: ids(:)
        ids => t(2:)%id
        if (size(ids) /= size(t) - 1) error stop 30
        total = sum(ids)
    end subroutine
end module

program pointer_component_section_01
use pointer_component_section_01_mod
implicit none
type :: t
    integer :: a
end type
type(t), target :: x(4)
type(row), target :: table(6)
type(row), allocatable, target :: dyn(:)
integer, pointer :: p(:)
real, pointer :: mid(:)
real(8), pointer :: px(:)
integer :: k, lo, hi, total

x%a = [1, 2, 3, 4]
p => x(2:3)%a
if (size(p) /= 2 .or. sum(p) /= 5) error stop 1
p(2) = 30
if (x(3)%a /= 30) error stop 2

do k = 1, 6
    table(k) = row(k, 0.5d0*k, [real(k), 10.0*k, 100.0*k])
end do
mid => table(:)%cells(2)
if (size(mid) /= 6) error stop 3
if (any(mid /= [10.0, 20.0, 30.0, 40.0, 50.0, 60.0])) error stop 4
mid => table(2:6:2)%cells(3)
if (size(mid) /= 3) error stop 5
if (any(mid /= [200.0, 400.0, 600.0])) error stop 6
lo = 3
hi = 5
px => table(lo:hi)%x
if (size(px) /= 3) error stop 7
if (any(px /= [1.5d0, 2.0d0, 2.5d0])) error stop 8
px(1) = -1.0d0
if (table(3)%x /= -1.0d0) error stop 9

associate (y => x(2:3)%a, z => table(5:6)%cells(1))
    if (any(y /= [2, 30])) error stop 10
    if (any(z /= [5.0, 6.0])) error stop 11
end associate

allocate(dyn(0:3))
do k = 0, 3
    dyn(k) = row(k, real(k, 8), [real(k), 10.0*k, 100.0*k])
end do
p => dyn(1:2)%id
if (any(p /= [1, 2])) error stop 12
mid => dyn(2:)%cells(1)
if (any(mid /= [2.0, 3.0])) error stop 13

call tail_ids(table, total)
if (total /= 20) error stop 14

print *, "OK"
end program
