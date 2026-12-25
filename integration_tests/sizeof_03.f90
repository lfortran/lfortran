module sizeof_03_m
! sizeof (a GNU extension) of derived types: types that refer to themselves,
! extended types and types with character components
implicit none
type :: tree
    integer :: key
    type(tree), pointer :: left => null()
    type(tree), pointer :: right => null()
end type
type :: many
    type(many), pointer :: next(:) => null()
    integer :: tag
end type
type :: forest
    type(tree) :: roots(2)
    integer :: n
end type
type :: base
    integer :: i
end type
type, extends(base) :: child
    integer :: j
end type
type, extends(child) :: grandchild
    real(8) :: x(2)
end type
type :: label
    character(30) :: text
    real(8) :: time
end type
contains
    integer(8) function bytes_children(c, n)
    integer, intent(in) :: n
    type(child), intent(in) :: c(n)
    bytes_children = sizeof(c)
    end function
end module

program sizeof_03
use sizeof_03_m
use iso_c_binding, only: c_loc, c_intptr_t
implicit none
type(tree) :: t
type(tree), pointer :: p
type(tree), allocatable :: v(:)
type(many) :: m, mm(3)
type(forest) :: f
type(child) :: c, cf(3)
type(grandchild) :: g
type(label), target :: l(2)
type(label), allocatable :: la(:)
integer :: empty(0)
integer(c_intptr_t) :: a1, a2

allocate(p, v(5), la(4))
if (sizeof(t) /= storage_size(t)/8) error stop 1
if (sizeof(t) /= 24) error stop 2
if (sizeof(p) /= 24) error stop 3
if (sizeof(v) /= 5*24) error stop 4
if (sizeof(m) /= storage_size(m)/8) error stop 5
if (sizeof(mm) /= 3*sizeof(m)) error stop 6
if (sizeof(m) < 16) error stop 7
if (sizeof(f) /= 56) error stop 8
if (sizeof(f%roots) /= 48) error stop 9

if (sizeof(c) /= 8) error stop 11
if (sizeof(cf) /= 24) error stop 12
if (sizeof(g) /= 24) error stop 13
if (sizeof(g%child) /= 8) error stop 14
if (bytes_children(cf, 3) /= 24) error stop 15
if (bytes_children(cf, 2) /= 16) error stop 16

a1 = transfer(c_loc(l(1)), a1)
a2 = transfer(c_loc(l(2)), a2)
if (sizeof(l(1)) /= a2 - a1) error stop 21
if (sizeof(l) /= 2*(a2 - a1)) error stop 22
if (sizeof(la) /= 4*(a2 - a1)) error stop 23

if (sizeof(empty) /= 0) error stop 31
deallocate(p, v, la)
print *, "ok"
end program
