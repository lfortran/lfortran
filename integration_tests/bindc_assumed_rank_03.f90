! The lower bounds of a nonallocatable nonpointer assumed-rank dummy of a
! bind(c) procedure are 1, whatever the actual argument has or C passes
module bindc_assumed_rank_03_m
use iso_c_binding, only: c_int
implicit none
contains

subroutine check1(d, first, n) bind(c)
    integer(c_int), intent(in) :: d(..)
    integer(c_int), value :: first, n
    if (rank(d) /= 1) error stop 1
    if (any(lbound(d) /= 1)) error stop 2
    if (any(ubound(d) /= n)) error stop 3
    select rank (d)
    rank (1)
        if (lbound(d, 1) /= 1) error stop 4
        if (ubound(d, 1) /= n) error stop 5
        if (d(1) /= first) error stop 6
        if (d(n) /= first + n - 1) error stop 7
    rank default
        error stop 8
    end select
end subroutine

subroutine check2(d, n1, n2) bind(c)
    integer(c_int), intent(inout) :: d(..)
    integer(c_int), value :: n1, n2
    select rank (d)
    rank (2)
        if (any(lbound(d) /= 1)) error stop 9
        if (any(ubound(d) /= [n1, n2])) error stop 10
        d(1, 1) = -1
        d(n1, n2) = -2
    rank default
        error stop 11
    end select
end subroutine

subroutine check_opt(d, first) bind(c)
    integer(c_int), intent(in), optional :: d(..)
    integer(c_int), value :: first
    if (.not. present(d)) return
    select rank (d)
    rank (1)
        if (lbound(d, 1) /= 1) error stop 12
        if (d(1) /= first) error stop 13
    rank default
        error stop 14
    end select
end subroutine

integer(c_int) function first_elem(d) bind(c)
    integer(c_int), intent(in) :: d(..)
    first_elem = -100
    select rank (d)
    rank (1)
        first_elem = d(1)
    end select
end function

subroutine check_alloc(d, lb) bind(c)
    integer(c_int), allocatable, intent(in) :: d(..)
    integer(c_int), value :: lb
    if (lbound(d, 1) /= lb) error stop 15
end subroutine

end module

program bindc_assumed_rank_03
use bindc_assumed_rank_03_m
implicit none
interface
    subroutine call_from_c() bind(c)
    end subroutine
end interface
integer(c_int), target :: a(4), b(2:5)
integer(c_int) :: m(0:1, 3)
integer(c_int), allocatable :: c(:)
integer(c_int), pointer :: p(:)
integer :: i

a = [1, 2, 3, 4]
b = [5, 6, 7, 8]
allocate(c(3:6))
c = [9, 10, 11, 12]
m = 0
p(7:) => b

call check1(a, 1, 4)
call check1(b, 5, 4)
call check1(c, 9, 4)
call check1(p, 5, 4)
call check1(b(3:5), 6, 3)
call check2(m, 2, 3)
if (m(0, 1) /= -1 .or. m(1, 3) /= -2) error stop 16
call check_opt(b, 5)
if (first_elem(b) /= 5) error stop 17
if (first_elem(c) /= 9) error stop 18
if (first_elem(b(3:5:2)) /= 6) error stop 19
call check_alloc(c, 3)
call call_from_c()
print *, "ok"
end program
