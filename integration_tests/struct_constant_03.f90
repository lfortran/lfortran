! Structure constants as initial values in the Fortran backend, and the order of
! the components in the declaration of the type.
module struct_constant_03_mod
implicit none
type :: point
    integer :: k
    real(8) :: x
    logical :: l
end type
type :: part
    integer :: a = 1
end type
type, extends(point) :: named
    character(3) :: c
    type(part), pointer :: p
    integer :: m(2)
end type
type :: pair
    integer :: k
    integer :: a
end type
type :: record
    sequence
    integer :: z
    integer :: y(2)
    integer :: b
end type
type(point) :: g = point(3, 1.5d0, .true.)
type(named) :: h = named(4, 2.5d0, .false., 'abc', null(), [5, 6])
end module

program struct_constant_03
use struct_constant_03_mod
implicit none
type(part), target :: t = part(8)
type(pair), parameter :: q = pair(5, 6)
type(pair) :: v
type(record) :: r
character(20) :: line
integer :: i, values(4)
if (g%k /= 3 .or. abs(g%x - 1.5d0) > 1d-12 .or. .not. g%l) error stop 1
if (h%k /= 4 .or. abs(h%x - 2.5d0) > 1d-12 .or. h%l) error stop 2
if (h%c /= 'abc' .or. associated(h%p) .or. any(h%m /= [5, 6])) error stop 3
call check(1)
call check(2)
write(line, '(2i3)') q
if (line /= '  5  6') error stop 8
i = 1
v = pair(i, 2)
if (v%k /= 1 .or. v%a /= 2) error stop 9
write(line, '(2i3)') v
if (line /= '  1  2') error stop 10
r = record(i, [2, 3], 4)
if (r%z /= 1 .or. any(r%y /= [2, 3]) .or. r%b /= 4) error stop 11
call storage(r, values)
if (any(values /= [1, 2, 3, 4])) error stop 12
contains
    subroutine storage(x, y)
        type(record), intent(in) :: x
        integer, intent(out) :: y(4)
        y = transfer(x, y)
    end subroutine
    subroutine check(call_number)
        integer, intent(in) :: call_number
        type(named), save :: v = named(7, 3.5d0, .true., 'xyz', null(), [8, 9])
        if (v%k /= 6 + call_number .or. .not. v%l .or. v%c /= 'xyz') error stop 4
        if (v%m(2) /= 9) error stop 5
        if (call_number == 1) then
            if (associated(v%p)) error stop 6
            v%p => t
        else
            if (v%p%a /= 8) error stop 7
        end if
        v%k = v%k + 1
    end subroutine
end program
