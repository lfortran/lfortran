module array_07_pack_mod
implicit none
type :: base_t
    integer :: i = 0
end type
type, extends(base_t) :: child_t
    integer :: j = 0
end type
integer :: calls = 0
contains

logical function next_mask()
calls = calls + 1
next_mask = .true.
end function

subroutine check_class(a, mask, n)
class(*), intent(in) :: a(3)
logical, intent(in) :: mask
integer, intent(in) :: n
if (size(pack(a, mask)) /= n) error stop
end subroutine

subroutine check_dummy(a, mask)
integer, intent(in) :: a(2, 3)
logical, intent(in) :: mask
integer, allocatable :: r(:)
r = pack(a, mask)
if (mask) then
    if (size(r) /= 6) error stop
    if (any(r /= [1, 2, 3, 4, 5, 6])) error stop
else
    if (size(r) /= 0) error stop
end if
end subroutine

subroutine check_arg(r, expected)
integer, intent(in) :: r(:), expected(:)
if (size(r) /= size(expected)) error stop
if (any(r /= expected)) error stop
end subroutine

subroutine check_arg_explicit(k, r, expected)
integer, intent(in) :: k, r(k), expected(k)
if (any(r /= expected)) error stop
end subroutine

end module

program array_07_pack
! PACK of a fixed-size array with a scalar mask. The mask was expanded to one
! element per array element, so the code grew with the size of the array.
use array_07_pack_mod
implicit none
integer, parameter :: n = 1500
integer, parameter :: c(2, 2) = reshape([1, 2, 3, 4], [2, 2])
integer, parameter :: c_all(4) = pack(c, .true.)
integer, parameter :: c_none(3) = pack(c, .false., [7, 8, 9])
logical, parameter :: yes = .true.
integer, save :: m(n, n), v(n*n)
integer :: a(2, 3), w(8), i
integer, allocatable :: r(:)
real(8) :: x(4)
complex :: z(2)
character(len=3) :: s(3)
character(len=:), allocatable :: t(:)
logical :: l
logical(1) :: l1
type(child_t) :: d(3)
type(child_t), allocatable :: dr(:)

w = [(-i, i = 1, 8)]

! Large arrays: constant and variable mask
m = 3
m(2, 1) = 5
m(n, n) = 7
v = pack(m, .true.)
if (v(1) /= 3 .or. v(2) /= 5 .or. v(n*n) /= 7) error stop
if (sum(v) /= 3*n*n + 6) error stop
l = .false.
r = pack(m, l)
if (size(r) /= 0) error stop
if (size(pack(m, yes)) /= n*n) error stop

! Small arrays of different types and kinds
a = reshape([1, 2, 3, 4, 5, 6], [2, 3])
call check_dummy(a, .true.)
call check_dummy(a, .false.)
r = pack(a(:, 2:3), mask=.true.)
if (size(r) /= 4) error stop
if (any(r /= [3, 4, 5, 6])) error stop
l1 = .true._1
if (any(pack(a, l1) /= [1, 2, 3, 4, 5, 6])) error stop
l1 = .false._1
if (size(pack(a, l1)) /= 0) error stop
x = [1.0d0, 2.0d0, 3.0d0, 4.0d0]
if (any(pack(x, .not. l) /= x)) error stop
z = [(1.0, 2.0), (3.0, 4.0)]
if (any(pack(z, .true.) /= z)) error stop
s = ["abc", "de ", "f  "]
t = pack(s, .true.)
if (len(t) /= 3 .or. size(t) /= 3) error stop
if (any(t /= s)) error stop
t = pack(s, l)
if (len(t) /= 3 .or. size(t) /= 0) error stop
if (any(pack([.true., .false.], .not. l) .neqv. [.true., .false.])) error stop

! As an actual argument
call check_arg(pack(a, .true.), [1, 2, 3, 4, 5, 6])
call check_arg(pack(a, l), w(1:0))
call check_arg(pack(a, .not. l), [1, 2, 3, 4, 5, 6])
call check_arg(pack(a(2, :), l1 .or. .true.), [2, 4, 6])
call check_arg_explicit(6, pack(a, .true.), [1, 2, 3, 4, 5, 6])

! VECTOR gives the size of the result
if (any(pack(a, .true., w) /= [1, 2, 3, 4, 5, 6, -7, -8])) error stop
if (any(pack(a, l, w) /= w)) error stop
if (size(pack(a, .false., w(1:7))) /= 7) error stop
call check_arg(pack(a, l, w(1:7)), w(1:7))
call check_arg(pack(a, .true., w(1:7)), [1, 2, 3, 4, 5, 6, -7])

! The mask is not evaluated once per element
r = pack(a, next_mask())
if (size(r) /= 6) error stop
if (calls > 2) error stop

! The mask changes in a loop, so the size of the result does too
do i = 1, 4
    r = pack(a(1, :), mod(i, 2) == 0)
    if (size(r) /= merge(3, 0, i == 2 .or. i == 4)) error stop
    if (size(r) > 0) then
        if (any(r /= [1, 3, 5])) error stop
    end if
end do

! Derived types
d%i = [1, 2, 3]
d%j = [4, 5, 6]
dr = pack(d, .true.)
if (size(dr) /= 3) error stop
if (any(dr%i /= [1, 2, 3]) .or. any(dr%j /= [4, 5, 6])) error stop
dr = pack(d, l)
if (size(dr) /= 0) error stop
call check_class(d, .true., 3)
call check_class(a(:, 1:2), .false., 0)

! Constant expressions are still evaluated at compile time
if (any(c_all /= [1, 2, 3, 4])) error stop
if (any(c_none /= [7, 8, 9])) error stop
print *, "ok"
end program
