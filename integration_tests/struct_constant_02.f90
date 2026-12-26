! A saved structure of a procedure with a constant initial value in the C
! backend: it is initialized once.
program struct_constant_02
implicit none
type :: item
    integer :: k
    integer :: m(3)
    real(8) :: x
end type
integer :: i
do i = 1, 3
    call check(i)
end do
contains

subroutine check(call_number)
    integer, intent(in) :: call_number
    type(item), save :: v = item(3, [4, 5, 6], 1.5d0)
    if (v%k /= 2 + call_number .or. v%m(2) /= 5 * call_number) error stop
    if (abs(v%x - 1.5d0) > 1d-12) error stop
    v%k = v%k + 1
    v%m(2) = v%m(2) + 5
end subroutine
end program
