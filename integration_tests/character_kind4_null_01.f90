! Null characters in constants of character(kind=4): alone, at the end and
! inside of a value, in initial values and in expressions (#21978).
module character_kind4_null_01_mod
implicit none
integer, parameter :: ck = selected_char_kind('ISO_10646')
character(1, ck), parameter :: nul = char(0, ck)
character(3, ck), parameter :: p_inside = ck_'a'//nul//ck_'b'
character(4, ck), parameter :: p_array(2) = [ck_'a'//nul//ck_'bc', nul//nul//nul//ck_'d']
character(1, ck) :: m_one = nul, m_same(2) = nul
character(2, ck) :: m_end = ck_'a'//nul
character(5, ck) :: m_short = ck_'abc'//nul
character(2, ck) :: m_long = nul//ck_'abc'
character(3, ck) :: m_wide = char(8364, ck)//nul//char(233, ck)
character(2, ck) :: m_array(3) = [ck_'a'//nul, nul//ck_'b', nul//nul]
character(4, ck) :: m_array_short(2) = [ck_'a'//nul, nul//ck_'b']
character(1, ck) :: m_array_long(2) = [nul//ck_'a', ck_'b'//nul]
character(3, ck) :: m_same_short(2) = nul
character(2, ck) :: m_large(300) = nul
character(3, ck) :: d_scalar, d_array(3)
data d_scalar /p_inside/, d_array /nul, 2*p_inside/
type :: t
    character(3, ck) :: s = ck_'a'//char(0, ck)
    character(2, ck) :: a(2) = [ck_'a'//char(0, ck), char(0, ck)//ck_'b']
    character(3, ck) :: same(2) = char(0, ck)
end type
type(t) :: m_t
character(3) :: one = 'a'//char(0), one_array(2) = [char(0)//'bc', 'a'//char(0)//'c']
! Constants of the other kind
character(4) :: k1 = ck_'a'//nul, k1_wide = char(233, ck)//nul, k1_array(2) = nul//ck_'b'
character(2), parameter :: k1_par = ck_'a'//nul
character(4, ck) :: k4 = 'a'//char(0)//'b', k4_wide = char(233), k4_array(2) = 'a'//char(0)//'b'
character(3, ck), parameter :: k4_par = 'a'//char(0)//'b'
contains

subroutine check_default(s, codes, at)
character(*), intent(in) :: s
integer, intent(in) :: codes(:), at
integer :: i
if (len(s) /= size(codes)) error stop
do i = 1, len(s)
    if (ichar(s(i:i)) /= codes(i)) then
        print *, 'wrong default', at, i, ichar(s(i:i))
        error stop
    end if
end do
end subroutine

subroutine check(s, codes, at)
character(*, ck), intent(in) :: s
integer, intent(in) :: codes(:), at
integer :: i
if (len(s) /= size(codes)) then
    print *, 'length', at
    error stop
end if
do i = 1, len(s)
    if (ichar(s(i:i)) /= codes(i)) then
        print *, 'wrong', at, i, ichar(s(i:i))
        error stop
    end if
end do
end subroutine

subroutine procedure_variables()
character(3, ck), save :: s = ck_'a'//nul
character(3, ck), save :: a(2) = [nul//ck_'b ', p_inside]
character(3, ck) :: x, y(2)
character(:, ck), allocatable :: z
type(t) :: v
call check(s, [97, 0, 32], 101)
call check(a(1), [0, 98, 32], 102)
call check(a(2), [97, 0, 98], 103)
x = nul
call check(x, [0, 32, 32], 104)
x = p_inside
call check(x, [97, 0, 98], 105)
y = nul//ck_'xyz'
call check(y(2), [0, 120, 121], 106)
y = [p_inside, ck_'a'//nul//nul]
call check(y(1), [97, 0, 98], 107)
call check(y(2), [97, 0, 0], 108)
z = ck_'a'//nul
call check(z, [97, 0], 109)
z = x//nul
call check(z, [97, 0, 98, 0], 110)
call check(v%s, [97, 0, 32], 111)
call check(v%a(2), [0, 98], 112)
call check(v%same(1), [0, 32, 32], 113)
end subroutine
end module

program character_kind4_null_01
use character_kind4_null_01_mod
implicit none
character(2, ck) :: s = ck_'a'//nul, a(2) = [nul//ck_'b', ck_'c'//nul]
character(3, ck) :: d
character(4) :: c1 = ck_'a'//nul, c1_array(2) = char(233, ck)//nul//ck_'b'
character(2), parameter :: c1_par = nul//ck_'b'
character(4, ck) :: c4 = 'a'//char(0)//'b', c4_array(2) = char(0)//char(233)
character(3, ck), parameter :: c4_par = char(0)//'b'
integer :: i
integer, parameter :: codes(3) = [(ichar(p_inside(i:i)), i = 1, 3)]
data d /ck_'q'/
call check(p_inside, [97, 0, 98], 1)
do i = 1, 2
    call check(p_array(i), merge([97, 0, 98, 99], [0, 0, 0, 100], i == 1), 2)
end do
if (any(codes /= [97, 0, 98])) error stop
call check(m_one, [0], 3)
call check(m_same(2), [0], 4)
call check(m_end, [97, 0], 5)
call check(m_short, [97, 98, 99, 0, 32], 6)
call check(m_long, [0, 97], 7)
call check(m_wide, [8364, 0, 233], 8)
call check(m_array(1), [97, 0], 9)
call check(m_array(2), [0, 98], 10)
call check(m_array(3), [0, 0], 11)
call check(m_array_short(1), [97, 0, 32, 32], 12)
call check(m_array_short(2), [0, 98, 32, 32], 13)
call check(m_array_long(1), [0], 14)
call check(m_array_long(2), [98], 15)
call check(m_same_short(2), [0, 32, 32], 16)
call check(m_large(300), [0, 32], 17)
call check(d_scalar, [97, 0, 98], 18)
call check(d_array(1), [0, 32, 32], 19)
call check(d_array(3), [97, 0, 98], 20)
call check(m_t%s, [97, 0, 32], 21)
call check(m_t%a(1), [97, 0], 22)
call check(m_t%a(2), [0, 98], 23)
call check(m_t%same(2), [0, 32, 32], 24)
call check(s, [97, 0], 25)
call check(a(1), [0, 98], 26)
call check(a(2), [99, 0], 27)
call check(d, [113, 32, 32], 28)
call check(p_inside(2:3), [0, 98], 29)
call check(repeat(nul, 2), [0, 0], 30)
call check(trim(ck_'a'//nul//ck_'  '), [97, 0], 31)
call check(achar(0, ck), [0], 32)
! Comparisons of constants
if (nul == ck_' ' .or. ck_'a'//nul == ck_'a' .or. p_inside == ck_'ab') error stop
if (nul > ck_'a' .or. nul >= ck_' ' .or. .not. ck_'a'//nul < ck_'a') error stop
if (.not. ck_'a'//nul//ck_' ' == ck_'a'//nul) error stop
if (char(8364, ck) < ck_'z' .or. char(65533, ck) > char(128512, ck)) error stop
call check(max(nul, ck_'a'), [97], 33)
call check(min(nul, ck_'a'), [0], 34)
call procedure_variables()
! Constants of the other kind
call check_default(k1, [97, 0, 32, 32], 201)
call check_default(k1_wide, [233, 0, 32, 32], 202)
call check_default(k1_array(2), [0, 98, 32, 32], 203)
call check_default(k1_par, [97, 0], 204)
call check(k4, [97, 0, 98, 32], 205)
call check(k4_wide, [233, 32, 32, 32], 206)
call check(k4_array(2), [97, 0, 98, 32], 207)
call check(k4_par, [97, 0, 98], 208)
call check_default(c1, [97, 0, 32, 32], 209)
call check_default(c1_array(1), [233, 0, 98, 32], 210)
call check_default(c1_par, [0, 98], 211)
call check(c4, [97, 0, 98, 32], 212)
call check(c4_array(2), [0, 233, 32, 32], 213)
call check(c4_par, [0, 98, 32], 214)
! Characters of default kind
if (ichar(one(2:2)) /= 0 .or. one(3:3) /= ' ') error stop
if (ichar(one_array(1)(1:1)) /= 0 .or. one_array(2)(3:3) /= 'c') error stop
end program
