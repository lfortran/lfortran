module select_type_74_mod
implicit none
type :: t
    integer :: i = 1
contains
    procedure :: get => t_get
end type
type, extends(t) :: u
    integer :: j = 2
end type
contains
integer function t_get(self)
class(t), intent(in) :: self
t_get = self%i
end function

subroutine set_class_is(p, n)
integer, intent(in) :: n
class(t) :: p(n)
select type (p)
class is (u)
    if (size(p) /= 3) error stop 1
    p(3)%j = 8
class default
    error stop 2
end select
end subroutine

subroutine set_type_is(p, n)
integer, intent(in) :: n
class(t) :: p(n)
select type (p)
type is (u)
    if (size(p) /= 3) error stop 3
    p(2)%j = 7
end select
end subroutine

subroutine check_bounds(p, m, n)
integer, intent(in) :: m, n
class(t) :: p(m:n)
integer :: k
select type (q => p)
type is (u)
    if (lbound(q, 1) /= m) error stop 4
    if (ubound(q, 1) /= n) error stop 5
    do k = m, n
        q(k)%j = 10*k
    end do
class default
    error stop 6
end select
select type (p)
type is (t)
    error stop 7
class default
    if (size(p) /= n - m + 1) error stop 8
    if (lbound(p, 1) /= m) error stop 9
    if (p(m)%get() /= 1) error stop 10
end select
end subroutine

subroutine set_rank2(p, m, n)
integer, intent(in) :: m, n
class(t), intent(inout) :: p(m, n)
select type (p)
type is (u)
    if (size(p, 1) /= m) error stop 11
    if (size(p, 2) /= n) error stop 12
    p(m, n)%j = 23
end select
end subroutine

subroutine set_const(p)
class(t) :: p(3)
select type (p)
class is (u)
    if (size(p) /= 3) error stop 13
    p(1)%j = 5
end select
end subroutine

integer function total(p, n) result(r)
integer, intent(in) :: n
class(t), intent(in) :: p(n)
integer :: k
r = 0
select type (p)
type is (u)
    r = sum(p%j) + count_u(p) + last_j(p, n)
    do k = 1, n
        r = r + p(k)%get()
    end do
end select
end function

integer function count_u(q)
type(u), intent(in) :: q(:)
count_u = size(q)
end function

integer function last_j(q, n)
integer, intent(in) :: n
type(u), intent(in) :: q(n)
last_j = q(n)%j
end function

subroutine set_optional(p, n)
integer, intent(in) :: n
class(t), optional, intent(inout) :: p(n)
if (.not. present(p)) error stop 14
select type (p)
class is (u)
    p(:)%j = 6
end select
end subroutine
end module

program select_type_74
use select_type_74_mod
implicit none
type(u) :: b(3), c(2, 3), d(4)
integer :: k

call set_class_is(b, 3)
if (b(3)%j /= 8) error stop 20
call set_type_is(b, 3)
if (b(2)%j /= 7) error stop 21
call set_const(b)
if (b(1)%j /= 5) error stop 22
if (total(b, 3) /= 5 + 7 + 8 + 3 + 8 + 3) error stop 23

call check_bounds(d, 2, 5)
do k = 1, 4
    if (d(k)%j /= 10*(k + 1)) error stop 24
end do

call set_rank2(c, 2, 3)
if (c(2, 3)%j /= 23) error stop 25
if (c(1, 1)%j /= 2) error stop 26

call set_optional(b, 3)
if (any(b%j /= 6)) error stop 27
print *, "ok"
end program
