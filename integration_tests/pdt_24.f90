! CLASS IS and TYPE IS type guards with a derived-type-spec of a
! parameterized derived type with kind type parameters, and the dynamic type
! that ALLOCATE with such a type-spec gives a polymorphic object
module pdt_24_mod
implicit none

type :: base(k)
    integer, kind :: k = 4
    integer(k) :: i
end type

type, extends(base) :: ext(m)
    integer, kind :: m = 4
    real(m) :: r
end type

contains

integer function classify(x) result(c)
    class(*), intent(in) :: x
    select type (x)
    class is (ext(4, 8))
        c = 1
        if (kind(x%r) /= 8) error stop 1
    class is (base(8))
        c = 2
        if (kind(x%i) /= 8) error stop 2
    class is (base(k=4))
        c = 3
        if (kind(x%i) /= 4) error stop 3
    class default
        c = 4
    end select
end function

end module

program pdt_24
use pdt_24_mod
implicit none
type(base(4)) :: b4
type(base(8)) :: b8
type(ext(4, 8)) :: e48
type(ext(4, 4)) :: e44
type(ext(8, 4)) :: e84
class(base(4)), allocatable :: p
class(*), allocatable :: u

if (classify(e48) /= 1) error stop 10
if (classify(b8) /= 2) error stop 11
if (classify(e84) /= 2) error stop 12
if (classify(b4) /= 3) error stop 13
if (classify(e44) /= 3) error stop 14
if (classify(1) /= 4) error stop 15

allocate(ext(4, 8) :: p)
p%i = 5
select type (p)
type is (ext(4, 8))
    p%r = 2.5_8
    if (kind(p%r) /= 8 .or. p%i /= 5) error stop 16
class default
    error stop 17
end select
if (classify(p) /= 1) error stop 18

allocate(base(k=8) :: u)
select type (u)
type is (base(4))
    error stop 19
type is (base(8))
    u%i = 3_8
class default
    error stop 20
end select
if (classify(u) /= 2) error stop 21
print *, "ok"
end program
