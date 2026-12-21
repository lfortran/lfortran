! An `intent(out)` dummy of a derived type whose array components have a
! scalar default gets every element of each component back, through a
! nonpolymorphic dummy, a polymorphic one (the type's reset procedure) and
! array-of-struct components alike.  Arrays whose default elements differ,
! or differ only in the sign of zero, keep every element's own value.
module intent_out_array_default_init_06_mod
implicit none

integer, parameter :: n = 1001

type :: table_t
    real(8) :: t(n) = 0d0
    real(4) :: r(n) = -2.5
    integer :: k(n) = 7
    integer(8) :: k8(4, 3) = -3_8
    complex(8) :: z(5) = (1d0, -2d0)
    logical :: l(6) = .true.
    integer :: steps(4) = [1, 2, 3, 4]
    real(8) :: zeros(3) = [0d0, -0d0, 0d0]
end type table_t

type :: tables_t
    type(table_t) :: tbl(3)
end type tables_t

contains

subroutine fill(x)
    type(tables_t), intent(out) :: x
    x%tbl(1)%t(1) = 1d0
end subroutine fill

subroutine fill_class(x)
    class(table_t), intent(out) :: x
    x%k(2) = 5
end subroutine fill_class

subroutine spoil(x)
    type(table_t), intent(inout) :: x
    x%t = 9d0
    x%r = 9.0
    x%k = 9
    x%k8 = 9_8
    x%z = (9d0, 9d0)
    x%l = .false.
    x%steps = 9
    x%zeros = 9d0
end subroutine spoil

subroutine check(x, t1, k2)
    type(table_t), intent(in) :: x
    real(8), intent(in) :: t1
    integer, intent(in) :: k2
    if (x%t(1) /= t1) error stop 1
    if (any(x%t(2:) /= 0d0)) error stop 2
    if (any(x%r /= -2.5)) error stop 3
    if (x%k(2) /= k2) error stop 4
    if (x%k(1) /= 7 .or. any(x%k(3:) /= 7)) error stop 5
    if (any(x%k8 /= -3_8)) error stop 6
    if (any(x%z /= (1d0, -2d0))) error stop 7
    if (.not. all(x%l)) error stop 8
    if (any(x%steps /= [1, 2, 3, 4])) error stop 9
    if (any(x%zeros /= 0d0)) error stop 10
    if (sign(1d0, x%zeros(1)) /= 1d0) error stop 11
    if (sign(1d0, x%zeros(2)) /= -1d0) error stop 12
    if (sign(1d0, x%zeros(3)) /= 1d0) error stop 13
end subroutine check

end module intent_out_array_default_init_06_mod

program intent_out_array_default_init_06
use intent_out_array_default_init_06_mod
implicit none
type(tables_t) :: x
type(table_t) :: y
integer :: i

do i = 1, 3
    call spoil(x%tbl(i))
end do
call fill(x)
call check(x%tbl(1), 1d0, 7)
call check(x%tbl(2), 0d0, 7)
call check(x%tbl(3), 0d0, 7)

call spoil(y)
call fill_class(y)
call check(y, 0d0, 5)
print *, "ok"
end program intent_out_array_default_init_06
