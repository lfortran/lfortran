! A defined assignment whose value is an array constructor, or a reshape of
! one, evaluates the value once and passes it to its subroutine, which an
! elemental one calls once per element.
module defined_assignment_value_01_m1
implicit none
integer :: ncalls = 0
type :: pt
    integer :: x = 0
contains
    procedure :: copy_pt
    generic :: assignment(=) => copy_pt
end type pt
contains
elemental subroutine copy_pt(lhs, rhs)
    class(pt), intent(inout) :: lhs
    class(pt), intent(in) :: rhs
    lhs%x = rhs%x + 1
end subroutine copy_pt

function mk(i) result(p)
    integer, intent(in) :: i
    type(pt) :: p
    ncalls = ncalls + 1
    p%x = i
end function mk
end module defined_assignment_value_01_m1

module defined_assignment_value_01_m2
use defined_assignment_value_01_m1, only: ncalls
implicit none
type :: t
    integer :: i = 0
end type t
type :: q
    integer :: v = 0
end type q
interface assignment(=)
    module procedure set_t, copy_q
end interface
contains
elemental subroutine set_t(lhs, rhs)
    type(t), intent(out) :: lhs
    integer, intent(in) :: rhs
    lhs%i = 2*rhs
end subroutine set_t

subroutine copy_q(lhs, rhs)
    type(q), intent(inout) :: lhs(:)
    type(q), intent(in) :: rhs(:)
    lhs%v = rhs%v + 100
end subroutine copy_q

function mkq(i) result(p)
    integer, intent(in) :: i
    type(q) :: p
    ncalls = ncalls + 1
    p%v = i
end function mkq

function num(i) result(r)
    integer, intent(in) :: i
    integer :: r
    ncalls = ncalls + 1
    r = i
end function num
end module defined_assignment_value_01_m2

program defined_assignment_value_01
implicit none
call check_type_bound(3)
call check_interface(3)

contains

subroutine check_type_bound(n)
    use defined_assignment_value_01_m1
    integer, intent(in) :: n
    type(pt) :: row(3)
    integer :: k

    row = [(pt(10*k), k = 1, n)]
    if (any(row%x /= [11, 21, 31])) error stop 1

    row = [(pt(20*k), k = 1, 3)]
    if (any(row%x /= [21, 41, 61])) error stop 2

    row = [pt(10), pt(20), pt(30)]
    if (any(row%x /= [11, 21, 31])) error stop 3

    row(2:3) = [(pt(5*k), k = 1, 2)]
    if (any(row%x /= [11, 6, 11])) error stop 4

    ncalls = 0
    row = [(mk(k), k = 1, n)]
    if (any(row%x /= [2, 3, 4])) error stop 5
    if (ncalls /= 3) error stop 6

    ncalls = 0
    row = [mk(7), mk(8), mk(9)]
    if (any(row%x /= [8, 9, 10])) error stop 7
    if (ncalls /= 3) error stop 8
    print *, row%x
end subroutine check_type_bound

subroutine check_interface(n)
    use defined_assignment_value_01_m2
    integer, intent(in) :: n
    type(t) :: a(3), b(2, 2)
    type(q) :: qs(3)
    integer :: k

    a = [4, 5, 6]
    if (any(a%i /= [8, 10, 12])) error stop 9

    a = [(k, k = 1, n)]
    if (any(a%i /= [2, 4, 6])) error stop 10

    ncalls = 0
    a = [(num(k), k = 1, n)]
    if (any(a%i /= [2, 4, 6])) error stop 11
    if (ncalls /= 3) error stop 12

    b = reshape([1, 2, 3, 4], [2, 2])
    if (any(b%i /= reshape([2, 4, 6, 8], [2, 2]))) error stop 13

    b = reshape([(k, k = 1, 4)], [2, 2])
    if (any(b%i /= reshape([2, 4, 6, 8], [2, 2]))) error stop 14

    ncalls = 0
    qs = [(mkq(k), k = 1, n)]
    if (any(qs%v /= [101, 102, 103])) error stop 15
    if (ncalls /= 3) error stop 16

    ncalls = 0
    qs = [mkq(4), mkq(5), mkq(6)]
    if (any(qs%v /= [104, 105, 106])) error stop 17
    if (ncalls /= 3) error stop 18
    print *, a%i
    print *, b%i
    print *, qs%v
end subroutine check_interface
end program defined_assignment_value_01
