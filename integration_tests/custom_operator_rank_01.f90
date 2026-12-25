! The specific procedures of a user-defined operator can differ only in the
! rank of a dummy argument, also when an operand is allocatable or a pointer.
module custom_operator_rank_01_mod
implicit none
type :: num
    integer :: i = 0
end type
type :: left
    integer :: i = 0
contains
    procedure :: left_int
    generic :: operator(.tb.) => left_int
end type
type :: right
    integer :: i = 0
contains
    procedure, pass(y) :: right_s, right_a1, right_a2
    generic :: operator(.tb.) => right_s, right_a1, right_a2
end type
interface operator(.rm.)
    module procedure from_s, from_a1, from_a2
end interface
interface operator(.nm.)
    module procedure num_s, num_a1, any_a2
end interface
interface operator(.op.)
    module procedure op_ss, op_1s, op_12
end interface
interface operator(.el.)
    module procedure el_s, el_a2
end interface
interface operator(.ar.)
    module procedure ar_any
end interface
contains
integer function from_s(x)
    real, intent(in) :: x
    from_s = nint(x)
end function
integer function from_a1(x)
    real, intent(in) :: x(:)
    from_a1 = 10*size(x) + nint(sum(x))
end function
integer function from_a2(x)
    real, intent(in) :: x(:, :)
    from_a2 = 100*size(x) + nint(sum(x))
end function
integer function num_s(x)
    class(num), intent(in) :: x
    num_s = x%i
end function
integer function num_a1(x)
    class(num), intent(in) :: x(:)
    num_a1 = 10*size(x) + x(1)%i
end function
integer function any_a2(x)
    class(*), intent(in) :: x(:, :)
    any_a2 = 100*size(x)
end function
integer function op_ss(x, y)
    integer, intent(in) :: x, y
    op_ss = x + y
end function
integer function op_1s(x, y)
    integer, intent(in) :: x(:), y
    op_1s = 10*size(x) + y
end function
integer function op_12(x, y)
    integer, intent(in) :: x(2), y(:, :)
    op_12 = 100*size(x) + size(y)
end function
elemental integer function el_s(x)
    integer, intent(in) :: x
    el_s = -x
end function
integer function el_a2(x)
    integer, intent(in) :: x(:, :)
    el_a2 = 100 + sum(x)
end function
integer function ar_any(x)
    integer, intent(in) :: x(..)
    ar_any = rank(x)
end function
integer function left_int(x, y)
    class(left), intent(in) :: x
    integer, intent(in) :: y
    left_int = x%i + y
end function
integer function right_s(x, y)
    class(left), intent(in) :: x
    class(right), intent(in) :: y
    right_s = 10*x%i + y%i
end function
integer function right_a1(x, y)
    class(left), intent(in) :: x(:)
    class(right), intent(in) :: y
    right_a1 = 100*size(x) + y%i
end function
integer function right_a2(x, y)
    class(left), intent(in) :: x(1, 2)
    class(right), intent(in) :: y
    right_a2 = 1000*size(x) + y%i
end function
end module

program custom_operator_rank_01
use custom_operator_rank_01_mod
implicit none
real, target :: t0, t1(3), t2(2, 3)
real, allocatable :: a0, a1(:), a2(:, :)
real, pointer :: p0, p1(:), p2(:, :)
integer, allocatable :: i0, i1(:), i2(:, :)
integer, pointer :: j1(:), j2(:, :)
integer :: k3(3) = 1
type(num), allocatable :: n1(:), n2(:, :)
class(num), allocatable :: c0, c1(:)
type(num), pointer :: q0, q1(:)
type(left) :: l0, l1(3), l2(2, 2)
type(left), allocatable :: m1(:)
type(right) :: r

t0 = 1
t1 = 1
t2 = 1
a0 = 2
allocate(a1(3), a2(2, 3))
a1 = 2
a2 = 2
p0 => t0
p1 => t1
p2 => t2
if (.rm. t0 /= 1 .or. .rm. t1 /= 33 .or. .rm. t2 /= 606) error stop
if (.rm. a0 /= 2 .or. .rm. a1 /= 36 .or. .rm. a2 /= 612) error stop
if (.rm. p0 /= 1 .or. .rm. p1 /= 33 .or. .rm. p2 /= 606) error stop
if (.rm. p2(:, 1) /= 22 .or. .rm. a2(1, :) /= 36 .or. .rm. p1(2) /= 1) error stop

allocate(n1(2), n2(2, 2), c0, c1(4), q0, q1(3))
c0%i = 5
q0%i = 6
c1%i = 7
q1%i = 8
if (.nm. n1 /= 20 .or. .nm. n2 /= 400) error stop
if (.nm. c0 /= 5 .or. .nm. c1 /= 47) error stop
if (.nm. q0 /= 6 .or. .nm. q1 /= 38) error stop

i0 = 3
allocate(i1(2), i2(2, 2), j1(2), j2(3, 2))
i1 = 1
i2 = 1
j1 = 1
j2 = 1
if ((i0 .op. 4) /= 7 .or. (i1 .op. i0) /= 23 .or. (j1 .op. 4) /= 24) error stop
if ((i1 .op. i2) /= 204 .or. (j1 .op. i2) /= 204 .or. (i1 .op. j2) /= 206) error stop

if (.el. i0 /= -3) error stop
if (any(.el. i1 /= [-1, -1]) .or. any(.el. j1 /= [-1, -1])) error stop
if (.el. i2 /= 104 .or. .el. j2 /= 106) error stop

if (.ar. i1 /= 1 .or. .ar. j2 /= 2) error stop
l0%i = 2
r%i = 5
allocate(m1(4))
if ((l0 .tb. 3) /= 5 .or. (l0 .tb. r) /= 25) error stop
if ((l1 .tb. r) /= 305 .or. (m1 .tb. r) /= 405) error stop
! An explicit-shape dummy argument can be smaller than the operand.
if ((l2 .tb. r) /= 2005 .or. (k3 .op. i2) /= 204) error stop
print *, .rm. a1, .rm. p2, .nm. c1, i1 .op. j2, .el. i2
deallocate(j1, j2, q0, q1)
end program
