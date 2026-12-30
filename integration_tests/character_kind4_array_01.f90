! Constant arrays of character(kind=4): in assignments with and without
! RESHAPE, as named constants, and as initial values of saved variables and
! of components.
module character_kind4_array_01_mod
implicit none
integer, parameter :: ck = selected_char_kind('ISO_10646')
character(3, ck), parameter :: names(4) = [ck_'abc', ck_'def', ck_'ghi', ck_'jkl']
character(2, ck), parameter :: greek(2) = [char(945, ck)//char(946, ck), char(8364, ck)//ck_'x']
character(4, ck) :: stored(3) = [ck_'one ', ck_'two ', ck_'four']
character(2, ck) :: same(3) = ck_'uv'
type :: labels
    integer :: before = 5
    character(3, ck) :: c(2, 2) = reshape([ck_'abc', ck_'def', ck_'ghi', ck_'jkl'], [2, 2])
    integer :: after = 6
end type
type :: tag
    sequence
    character(3, ck) :: s = ck_'uv'
    character(2, ck) :: c(2) = [ck_'ab', ck_'cd']
end type
contains

subroutine check(s, expected)
character(*, ck), intent(in) :: s
character(*), intent(in) :: expected
integer :: i
if (len(s) /= len(expected)) error stop
do i = 1, len(s)
    if (ichar(s(i:i)) /= iachar(expected(i:i))) error stop
end do
end subroutine

subroutine check_grid(a)
character(3, ck), intent(in) :: a(:, :)
if (size(a, 1) /= 2 .or. size(a, 2) /= 2) error stop
call check(a(1, 1), 'abc')
call check(a(2, 1), 'def')
call check(a(1, 2), 'ghi')
call check(a(2, 2), 'jkl')
end subroutine
end module

subroutine assignments()
use character_kind4_array_01_mod
implicit none
character(3, ck), pointer :: p(:, :), q(:)
character(3, ck), allocatable :: a(:, :), cube(:, :, :)
character(3, ck), target :: t(3, 2)
character(3, ck) :: grid(2, 2), whole(2, 2)
character(12, ck) :: line
integer(4) :: codes(12)
integer :: i
character(3, ck) :: other(4)
equivalence (whole, line), (other, codes)

allocate(p(2, 2), q(4), a(2, 2), cube(2, 1, 2))
p = reshape([ck_'abc', ck_'def', ck_'ghi', ck_'jkl'], [2, 2])
call check_grid(p)
a = reshape([ck_'abc', ck_'def', ck_'ghi', ck_'jkl'], [2, 2])
call check_grid(a)
grid = reshape([ck_'abc', ck_'def', ck_'ghi', ck_'jkl'], [2, 2])
call check_grid(grid)
p = ck_'...'
p = reshape(names, [2, 2])
call check_grid(p)
t = ck_'xyz'
t(1:3:2, :) = reshape([ck_'abc', ck_'def', ck_'ghi', ck_'jkl'], [2, 2])
call check_grid(t(1:3:2, :))
call check(t(2, 2), 'xyz')
cube = reshape([ck_'abc', ck_'def', ck_'ghi', ck_'jkl'], [2, 1, 2])
call check(cube(2, 1, 1), 'def')
call check(cube(1, 1, 2), 'ghi')
q = [ck_'abc', ck_'def', ck_'ghi', ck_'jkl']
call check(q(4), 'jkl')

whole = reshape([ck_'abc', ck_'def', ck_'ghi', ck_'jkl'], [2, 2])
call check_grid(whole)
call check(line, 'abcdefghijkl')
other = [ck_'abc', ck_'def', ck_'ghi', ck_'jkl']
if (any(codes /= [(iachar('a') + i, i = 0, 11)])) error stop
deallocate(p, q)
end subroutine

subroutine initial_values(call_number)
use character_kind4_array_01_mod
implicit none
integer, intent(in) :: call_number
character(3, ck) :: a(2, 2), b(3)
character(1, ck), save :: c(8)
data a /ck_'abc', ck_'def', ck_'ghi', ck_'jkl'/, b /ck_'m', 2*ck_'nopq'/
if (call_number == 1) then
    call check_grid(a)
    c = ck_'r'
    c(8) = ck_'s'
else
    call check(a(1, 1), 'xyz')
    call check(a(2, 2), 'jkl')
end if
call check(b(1), 'm  ')
call check(b(3), 'nop')
call check(c(5), 'r')
call check(c(8), 's')
a(1, 1) = ck_'xyz'
end subroutine

program character_kind4_array_01
use character_kind4_array_01_mod
implicit none
type(labels) :: l
type(tag) :: g
type(labels), allocatable :: m(:)
integer :: i
do i = 1, 4
    if (ichar(names(i)(2:2)) /= iachar('b') + 3*(i - 1)) error stop
end do
do i = 1, 2
    if (ichar(greek(i)(1:1)) /= merge(945, 8364, i == 1)) error stop
    if (ichar(greek(i)(2:2)) /= merge(946, iachar('x'), i == 1)) error stop
end do
call check(stored(1), 'one ')
call check(stored(3), 'four')
stored(2) = ck_'2'
call check(stored(2), '2   ')
call check(same(3), 'uv')
call check_grid(l%c)
allocate(m(2))
call check_grid(m(2)%c)
if (l%before /= 5 .or. l%after /= 6 .or. m(2)%after /= 6) error stop
deallocate(m)
call check(g%s, 'uv ')
call check(g%c(1), 'ab')
call check(g%c(2), 'cd')
call assignments()
do i = 1, 2
    call initial_values(i)
end do
end program
