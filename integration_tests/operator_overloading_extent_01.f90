! A defined operation as the actual argument of a function whose result has
! an extent that depends on the size of that argument.
module operator_overloading_extent_01_mod
implicit none
type :: num
    integer :: i = 0
end type
interface operator(+)
    module procedure add
end interface
interface operator(-)
    module procedure neg
end interface
interface operator(.join.)
    module procedure join
end interface
interface operator(<)
    module procedure less
end interface
interface operator(.and.)
    module procedure both
end interface
contains
function add(a, b) result(r)
    type(num), intent(in) :: a(:), b(:)
    type(num) :: r(size(a))
    r%i = a%i + b%i
end function
function neg(a) result(r)
    type(num), intent(in) :: a(:)
    type(num) :: r(size(a))
    r%i = -a%i
end function
function join(a, b) result(r)
    type(num), intent(in) :: a(:), b(:)
    type(num) :: r(size(a) + size(b))
    r(1:size(a)) = a
    r(size(a)+1:) = b
end function
function less(a, b) result(r)
    type(num), intent(in) :: a(:), b(:)
    logical :: r(size(a))
    r = a%i < b%i
end function
function both(a, b) result(r)
    type(num), intent(in) :: a(:), b(:)
    type(num) :: r(2*size(a))
    r(1:size(a)) = b
    r(size(a)+1:) = a
end function
function twice(a) result(r)
    type(num), intent(in) :: a(:)
    type(num) :: r(size(a))
    r%i = 2*a%i
end function
function flip(l) result(r)
    logical, intent(in) :: l(:)
    logical :: r(size(l))
    r = .not. l
end function
end module

program operator_overloading_extent_01
use operator_overloading_extent_01_mod
implicit none
type(num) :: a(3), b(3), c(6)
a%i = [1, 2, 3]
b = twice(a + a)
if (any(b%i /= [4, 8, 12])) error stop
b = twice(-a)
if (any(b%i /= [-2, -4, -6])) error stop
c = twice(a .join. b)
if (any(c%i /= [2, 4, 6, -4, -8, -12])) error stop
if (size(twice(a .join. b)) /= 6) error stop
c = twice(a .and. b)
if (any(c%i /= [-4, -8, -12, 2, 4, 6])) error stop
if (size(twice(a .and. b)) /= 6) error stop
b = twice(twice(a) + a(3:1:-1))
if (any(b%i /= [10, 12, 14])) error stop
if (any(flip(a < b))) error stop
print *, b%i, c%i
end program
