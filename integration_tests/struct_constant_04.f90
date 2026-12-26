! Arrays of structures with a constant initial value, in the main program and
! as saved local variables, which keep their value between calls.
program struct_constant_04
implicit none
type :: inner
    integer :: a = 3
    real :: b(2) = [1.0, 2.0]
end type
type :: item
    integer :: k
    character(3) :: c
    type(inner) :: n
    logical :: l = .true.
end type
type(inner) :: g(2) = [inner(5, [6.0, 7.0]), inner(8)]
if (g(1)%a /= 5 .or. abs(g(1)%b(2) - 7.0) > 1e-6) error stop 1
if (g(2)%a /= 8 .or. abs(g(2)%b(1) - 1.0) > 1e-6) error stop 2
call check(1)
call check(2)
contains
    subroutine check(call_number)
        integer, intent(in) :: call_number
        type(item), save :: v(0:1, 2:3) = reshape([item(1, 'abc', inner(4, [5.0, 6.0])), &
            item(2, 'def', inner()), item(3, 'ghi', inner()), &
            item(4, 'jkl', inner(9), .false.)], [2, 2])
        type(inner), save :: w(3) = inner(7)
        if (v(1, 2)%k /= 1 + call_number .or. v(0, 3)%k /= 3) error stop 3
        if (v(0, 3)%c /= 'ghi' .or. v(1, 3)%c /= 'jkl') error stop 4
        if (abs(v(0, 2)%n%b(2) - 6.0) > 1e-6 .or. v(1, 2)%n%a /= 3) error stop 5
        if (.not. v(0, 2)%l .or. v(1, 3)%l .or. v(1, 3)%n%a /= 9) error stop 6
        if (w(2)%a /= 7 .or. w(3)%a /= 6 + call_number) error stop 7
        if (abs(w(1)%b(2) - 2.0) > 1e-6) error stop 8
        v(1, 2)%k = v(1, 2)%k + 1
        w(3)%a = w(3)%a + 1
    end subroutine
end program
