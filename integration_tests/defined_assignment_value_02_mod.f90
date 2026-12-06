module defined_assignment_value_02_m1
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

subroutine fill(row, n)
    type(pt), intent(inout) :: row(:)
    integer, intent(in) :: n
    integer :: k
    row = [(pt(10*k), k = 1, n)]
end subroutine fill

subroutine fill_calls(row)
    type(pt), intent(inout) :: row(3)
    row = [mk(4), mk(5), mk(6)]
end subroutine fill_calls

subroutine reverse(b)
    type(pt), intent(inout) :: b(4)
    b(4:1:-1) = b
end subroutine reverse

subroutine reverse_rank(b)
    type(pt), intent(inout) :: b(..)
    select rank (b)
    rank (1)
        b(4:1:-1) = b
    end select
end subroutine reverse_rank
end module defined_assignment_value_02_m1

module defined_assignment_value_02_m2
use defined_assignment_value_02_m1, only: ncalls
implicit none
type :: t
    integer :: i = 0
end type t
interface assignment(=)
    module procedure set_t, copy_t
end interface
contains
elemental subroutine set_t(lhs, rhs)
    type(t), intent(out) :: lhs
    integer, intent(in) :: rhs
    lhs%i = 2*rhs
end subroutine set_t

elemental subroutine copy_t(lhs, rhs)
    type(t), intent(out) :: lhs
    type(t), intent(in) :: rhs
    lhs%i = rhs%i + 1
end subroutine copy_t

function iv(n) result(r)
    integer, intent(in) :: n
    integer :: r(n)
    integer :: k
    ncalls = ncalls + 1
    r = [(10*k, k = 1, n)]
end function iv

subroutine fill_sum(a)
    type(t), intent(inout) :: a(3)
    a = sum(iv(3))
end subroutine fill_sum

subroutine fill_ints(a)
    type(t), intent(inout) :: a(3)
    a = [4, 5, 6]
end subroutine fill_ints
end module defined_assignment_value_02_m2
