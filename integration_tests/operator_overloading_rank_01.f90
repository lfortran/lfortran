! The specific procedures of a defined binary operator can differ only in the
! rank of their array dummy arguments.
module operator_overloading_rank_01_mod
implicit none
type :: num
    integer :: i = 0
end type
interface operator(+)
    module procedure add_i1, add_i2, add_12
end interface
interface operator(==)
    module procedure eq1, eq2
end interface
interface operator(.max.)
    module procedure max2, max1
end interface
interface operator(-)
    module procedure any1, any0, any2
end interface
interface operator(/)
    module procedure any_rank
end interface
contains
function add_i1(i, a) result(r)
    integer, intent(in) :: i
    type(num), intent(in) :: a(:)
    type(num) :: r(size(a))
    r%i = i + a%i
end function
function add_i2(i, a) result(r)
    integer, intent(in) :: i
    type(num), intent(in) :: a(:, :)
    type(num) :: r(size(a, 1), size(a, 2))
    r%i = i + 10*a%i
end function
integer function add_12(a, b)
    type(num), intent(in) :: a(:), b(:, :)
    add_12 = sum(a%i) + 100*sum(b%i)
end function
logical function eq1(a, b)
    type(num), intent(in) :: a(:), b(:)
    eq1 = all(a%i == b%i)
end function
logical function eq2(a, b)
    type(num), intent(in) :: a(:, :), b(:, :)
    eq2 = .not. all(a%i == b%i)
end function
integer function max1(a, i)
    type(num), intent(in) :: a(:)
    integer, intent(in) :: i
    max1 = max(maxval(a%i), i)
end function
integer function max2(a, i)
    type(num), intent(in) :: a(:, :)
    integer, intent(in) :: i
    max2 = 10*max(maxval(a%i), i)
end function
integer function any0(a, b)
    type(num), intent(in) :: a
    class(*), intent(in) :: b
    any0 = a%i
    select type (b)
    type is (integer)
        any0 = a%i - b
    end select
end function
integer function any1(a, b)
    type(num), intent(in) :: a
    class(*), intent(in) :: b(:)
    any1 = a%i + 10*size(b)
end function
integer function any2(a, b)
    type(num), intent(in) :: a
    class(*), intent(in) :: b(:, :)
    any2 = a%i + 100*size(b)
end function
integer function any_rank(a, b)
    type(num), intent(in) :: a
    class(*), intent(in) :: b(..)
    any_rank = a%i + 1000*rank(b)
end function
end module

program operator_overloading_rank_01
use operator_overloading_rank_01_mod
implicit none
type(num) :: v(3), w(3), a(2, 3), b(2, 3)
integer :: k(4), m(2, 4)
v%i = [1, 2, 3]
a%i = reshape([1, 2, 3, 4, 5, 6], [2, 3])
w = 4 + v
b = 4 + a
if (any(w%i /= [5, 6, 7])) error stop
if (any(b%i /= reshape([14, 24, 34, 44, 54, 64], [2, 3]))) error stop
if (v + a /= 2106) error stop
if (.not. v == v) error stop
if (a == a) error stop
if (.not. a == b) error stop
if ((v .max. 2) /= 3) error stop
if ((a .max. 2) /= 60) error stop
if ((a(1, :) .max. 7) /= 7) error stop
! A class(*) dummy takes any type, but not any rank.
k = 1
m = 1
if (v(3) - 1 /= 2) error stop
if (v(3) - k /= 43) error stop
if (v(3) - m /= 803) error stop
if (v(3) - a /= 603) error stop
if (v(3) / 1 /= 3) error stop
if (v(3) / k /= 1003) error stop
if (v(3) / m /= 2003) error stop
print *, w%i, b%i
end program
