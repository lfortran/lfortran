! ALLOCATE with a derived-type-spec of a parameterized derived type with
! kind type parameters, given positionally, by keyword or by default, and of
! an ordinary derived type
module pdt_23_mod
implicit none

type :: pt(k)
    integer, kind :: k = 4
    real(k) :: x
end type

type :: base(k)
    integer, kind :: k = 4
    integer(k) :: i
end type

type, extends(base) :: ext(m)
    integer, kind :: m = 4
    real(m) :: r
end type

type :: plain
    integer :: v = 3
end type

end module

program pdt_23
use pdt_23_mod
implicit none
type(pt), allocatable :: s4
type(pt(8)), allocatable :: s8, a8(:)
type(plain), allocatable :: q, qa(:)
class(base(4)), allocatable :: p
class(base(8)), allocatable :: p8
class(*), allocatable :: u
type(ext(4, 8)) :: e48
type(base(4)) :: b4
type(pt(8)) :: t8

allocate(pt :: s4)
s4%x = 1.25
if (kind(s4%x) /= 4 .or. s4%x /= 1.25) error stop 1

allocate(pt(8) :: s8)
if (kind(s8%x) /= 8) error stop 2
deallocate(s8)
allocate(pt(k=8) :: s8)
s8%x = 2.5_8
if (kind(s8%x) /= 8 .or. s8%x /= 2.5_8) error stop 3
deallocate(s8)

allocate(pt(8) :: s8, a8(3))
a8(:)%x = 0.5_8
if (size(a8) /= 3 .or. kind(a8(2)%x) /= 8) error stop 4
if (sum(a8%x) /= 1.5_8) error stop 5

allocate(plain :: q, qa(2))
if (q%v /= 3 .or. size(qa) /= 2 .or. qa(2)%v /= 3) error stop 6

allocate(ext(4, 8) :: p)
p%i = 7
if (p%i /= 7) error stop 7
if (.not. same_type_as(p, e48)) error stop 8
deallocate(p)
allocate(base(k=4) :: p)
if (.not. same_type_as(p, b4)) error stop 9
allocate(ext(8, m=4) :: p8)
p8%i = 9_8
if (kind(p8%i) /= 8 .or. p8%i /= 9_8) error stop 10

allocate(pt(8) :: u)
if (.not. same_type_as(u, t8)) error stop 11
print *, "ok"
end program
