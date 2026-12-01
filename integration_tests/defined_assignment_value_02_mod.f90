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
end module defined_assignment_value_02_m1

module defined_assignment_value_02_m2
implicit none
type :: t
    integer :: i = 0
end type t
interface assignment(=)
    module procedure set_t
end interface
contains
elemental subroutine set_t(lhs, rhs)
    type(t), intent(out) :: lhs
    integer, intent(in) :: rhs
    lhs%i = 2*rhs
end subroutine set_t

subroutine fill_ints(a)
    type(t), intent(inout) :: a(3)
    a = [4, 5, 6]
end subroutine fill_ints
end module defined_assignment_value_02_m2
