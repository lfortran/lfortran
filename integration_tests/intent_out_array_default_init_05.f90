! A nonpolymorphic scalar `intent(out)` dummy of a derived type must
! default-initialize the elements of any derived-type array components
! (F2018 8.5.10), including nested, multidimensional, inherited, and
! allocatable-bearing element types, alongside intrinsic array defaults.
module intent_out_array_default_init_05_mod
implicit none

type :: inner
    integer :: v = 42
end type inner

type :: t
    integer :: a(3) = [7, 8, 9]
    type(inner) :: c(2)
end type t

type :: outer
    type(t) :: sub
    type(inner) :: grid(2, 2)
end type outer

type, extends(t) :: child
    integer :: extra = 99
end type child

type :: inner_alloc
    integer :: v = 13
    integer, allocatable :: buf(:)
end type inner_alloc

type :: holder
    type(inner_alloc) :: items(2)
end type holder

contains

subroutine reset_t(x)
    type(t), intent(out) :: x
end subroutine reset_t

subroutine reset_outer(x)
    type(outer), intent(out) :: x
end subroutine reset_outer

subroutine reset_child(x)
    type(child), intent(out) :: x
end subroutine reset_child

subroutine reset_holder(x)
    type(holder), intent(out) :: x
end subroutine reset_holder

end module intent_out_array_default_init_05_mod

program intent_out_array_default_init_05
use intent_out_array_default_init_05_mod
implicit none

type(t) :: y
type(outer) :: o
type(child) :: ch
type(holder) :: h

y%a = -1
y%c(1)%v = 9
y%c(2)%v = 17
call reset_t(y)
if (any(y%a /= [7, 8, 9])) error stop 1
if (y%c(1)%v /= 42 .or. y%c(2)%v /= 42) error stop 2

o%sub%a = -2
o%sub%c(1)%v = 1
o%sub%c(2)%v = 2
o%grid(1, 1)%v = 11
o%grid(2, 1)%v = 21
o%grid(1, 2)%v = 12
o%grid(2, 2)%v = 22
call reset_outer(o)
if (any(o%sub%a /= [7, 8, 9])) error stop 3
if (o%sub%c(1)%v /= 42 .or. o%sub%c(2)%v /= 42) error stop 4
if (any(o%grid%v /= 42)) error stop 5

ch%a = -3
ch%c(1)%v = 5
ch%c(2)%v = 6
ch%extra = -99
call reset_child(ch)
if (any(ch%a /= [7, 8, 9])) error stop 6
if (ch%c(1)%v /= 42 .or. ch%c(2)%v /= 42) error stop 7
if (ch%extra /= 99) error stop 8

allocate(h%items(1)%buf(3))
h%items(1)%buf = [1, 2, 3]
h%items(1)%v = -5
h%items(2)%v = -6
call reset_holder(h)
if (allocated(h%items(1)%buf)) error stop 9
if (allocated(h%items(2)%buf)) error stop 10
if (h%items(1)%v /= 13 .or. h%items(2)%v /= 13) error stop 11

print *, "ok"
end program intent_out_array_default_init_05
