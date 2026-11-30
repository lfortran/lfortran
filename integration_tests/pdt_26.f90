! A structure constructor with a type parameter list, `t(8)(x=1)`, of a
! parameterized derived type `t` that a generic interface `t` also names
module pdt_26_mod
implicit none

type :: pt(k)
    integer, kind :: k = 4
    real(k) :: x
    integer :: n = 1
end type

interface pt
    module procedure make_pt
end interface

contains

function make_pt(v) result(r)
    integer, intent(in) :: v
    type(pt(8)) :: r
    r%x = 2 * v
    r%n = -1
end function

end module

program pdt_26
use pdt_26_mod
implicit none
type(pt(8)) :: a
type(pt(4)) :: b

a = pt(8)(x=1.0_8)
if (a%x /= 1 .or. a%n /= 1) error stop 1
a = pt(k=8)(3.0_8, 4)
if (a%x /= 3 .or. a%n /= 4) error stop 2
a = pt(8)(n=5, x=6.0_8)
if (a%x /= 6 .or. a%n /= 5) error stop 3
a = pt(5)
if (a%x /= 10 .or. a%n /= -1) error stop 4
b = pt(4)(2.5)
if (b%x /= 2.5 .or. b%n /= 1 .or. kind(b%x) /= 4) error stop 5
print *, "ok"
end program
