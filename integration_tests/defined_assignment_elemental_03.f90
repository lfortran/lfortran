! An elemental defined assignment whose value is an array constructor or
! an array intrinsic calls the subroutine for each element.
module defined_assignment_elemental_03_m
implicit none
type :: t
    integer :: i = 0
end type t
interface assignment(=)
    module procedure set_e
end interface
contains
elemental subroutine set_e(lhs, rhs)
    type(t), intent(out) :: lhs
    integer, intent(in) :: rhs
    lhs%i = rhs + 100
end subroutine set_e
end module defined_assignment_elemental_03_m

module defined_assignment_elemental_03_m2
implicit none
type :: s
    integer :: i = 0
contains
    procedure :: set_s
    generic :: assignment(=) => set_s
end type s
contains
elemental subroutine set_s(lhs, rhs)
    class(s), intent(inout) :: lhs
    integer, intent(in) :: rhs
    lhs%i = rhs + 200
end subroutine set_s
subroutine check_s()
    type(s) :: e(3)
    e = [1, 2, 3]
    if (any(e%i /= [201, 202, 203])) error stop 11
    print *, e%i
end subroutine check_s
end module defined_assignment_elemental_03_m2

program defined_assignment_elemental_03
use defined_assignment_elemental_03_m
use defined_assignment_elemental_03_m2, only: check_s
implicit none
type(t) :: a(3), c(5), b(2, 2)
type(t), allocatable :: d(:)
integer :: x, y, z, i
integer :: v(2), w(4)
x = 4
y = 5
z = 6
v = [7, 8]
w = [1, 2, 3, 4]

a = [4, 5, 6]
if (any(a%i /= [104, 105, 106])) error stop 1

a = [x, z, y]
if (any(a%i /= [104, 106, 105])) error stop 2

a = [(i * 2, i = 1, 3)]
if (any(a%i /= [102, 104, 106])) error stop 3

a = [v, 9]
if (any(a%i /= [107, 108, 109])) error stop 4

c(2:4) = [1, 2, 3]
if (any(c%i /= [0, 101, 102, 103, 0])) error stop 5

allocate(d(3))
d = [6, 5, 4]
if (any(d%i /= [106, 105, 104])) error stop 6

b = reshape([1, 2, 3, 4], [2, 2])
if (any(b%i /= reshape([101, 102, 103, 104], [2, 2]))) error stop 7

b = reshape(w, [2, 2])
if (any(b%i /= reshape([101, 102, 103, 104], [2, 2]))) error stop 8

a = cshift([x, y, z], 1)
if (any(a%i /= [105, 106, 104])) error stop 9

a = spread(7, 1, 3)
if (any(a%i /= 107)) error stop 10

call check_s()

print *, a%i, b%i
end program defined_assignment_elemental_03
