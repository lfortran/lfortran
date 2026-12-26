! Initial values of character(kind=4) variables: in modules, with SAVE, in the
! main program and with DATA, shorter and longer than the variable, with
! characters outside of ASCII, and arrays without an initial value.
module character_kind4_array_03_mod
implicit none
integer, parameter :: ck = selected_char_kind('ISO_10646')
character(2, ck) :: m_init(2) = [ck_'ab', ck_'cd']
character(2, ck) :: m_none(3)
character(4, ck) :: m_short(2) = [ck_'ab', ck_'cd']
character(1, ck) :: m_long(2) = [ck_'ab', ck_'cd']
character(3, ck) :: m_wide(2) = [char(233, ck)//char(8364, ck), char(128512, ck)//ck_'x']
character(3, ck) :: m_same(2) = char(945, ck)
character(2, ck) :: m_same_long(2) = char(945, ck)//char(946, ck)//char(947, ck)
character(3, ck) :: m_large(300) = char(8364, ck)//ck_'x'
character(2, ck) :: m_2d(2, 2) = reshape([ck_'ab', ck_'cd', ck_'ef', ck_'gh'], [2, 2])
character(3, ck) :: s_short = ck_'z', s_long = ck_'wxyzt', s_wide = char(8364, ck)//char(233, ck)
character(3, ck) :: s_none
character(2, ck) :: d_all(3), d_part(3), d_scalar
data d_all /ck_'a', 2*ck_'bcd'/, d_part(2) /ck_'q'/, d_scalar /ck_'e'/
character(3) :: one(3) = ['abc', 'de ', 'f  '], one_same(2) = 'x'
contains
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
subroutine saved(n)
integer, intent(in) :: n
character(2, ck), save :: v(2) = [ck_'ab', ck_'cd']
character(2, ck), save :: w(3)
character(3, ck), save :: x(2) = [char(233, ck), ck_'b']
character(2, ck) :: implicit_save(2) = ck_'k'
character(3, ck), save :: sc = ck_'st', sw = char(945, ck)//char(8364, ck)
character(3, ck), save :: large(300) = char(945, ck)
if (n == 1) then
    call check(v(1), [97, 98], 101)
    call check(v(2), [99, 100], 102)
    w = ck_'r'
    w(3) = ck_'uv'
    v(1) = ck_'yz'
    call check(sc, [115, 116, 32], 103)
    call check(sw, [945, 8364, 32], 106)
    call check(large(300), [945, 32, 32], 107)
    call check(x(1), [233, 32, 32], 104)
    x(2) = x(1)
    call check(implicit_save(2), [107, 32], 105)
else
    call check(v(1), [121, 122], 111)
    call check(v(2), [99, 100], 112)
    call check(w(1), [114, 32], 113)
    call check(w(3), [117, 118], 114)
    call check(x(2), [233, 32, 32], 115)
end if
end subroutine
end module
program character_kind4_array_03
use character_kind4_array_03_mod
implicit none
character(2, ck) :: p_init(2) = [ck_'ab', ck_'cd'], p_none(2), p_data(2)
character(4, ck) :: p_short(2) = [ck_'ab', ck_'cd'], copy(2)
character(2, ck) :: p_long(2) = [ck_'abc', ck_'def'], whole(2, 2)
character(3, ck) :: p_same(2) = char(8364, ck), p_large(300) = char(945, ck)//char(946, ck)
character(3, ck) :: p_wide(2) = [char(233, ck), char(8364, ck)], p_s = char(233, ck)
integer :: k
data p_data /ck_'m', ck_'nop'/
call check(m_init(1), [97, 98], 1)
call check(m_init(2), [99, 100], 2)
m_none(1) = ck_'ab'
m_none(2) = ck_'c'
m_none(3) = ck_'def'
call check(m_none(1), [97, 98], 3)
call check(m_none(2), [99, 32], 4)
call check(m_none(3), [100, 101], 5)
call check(m_short(1), [97, 98, 32, 32], 6)
call check(m_short(2), [99, 100, 32, 32], 7)
call check(m_long(1), [97], 8)
call check(m_long(2), [99], 9)
call check(m_wide(1), [233, 8364, 32], 10)
call check(m_wide(2), [128512, 120, 32], 11)
call check(m_same(1), [945, 32, 32], 12)
call check(m_same(2), [945, 32, 32], 13)
call check(m_2d(2, 1), [99, 100], 14)
call check(m_2d(1, 2), [101, 102], 15)
call check(s_short, [122, 32, 32], 16)
call check(s_long, [119, 120, 121], 17)
call check(s_wide, [8364, 233, 32], 18)
s_none = ck_'j'
call check(s_none, [106, 32, 32], 19)
call check(d_all(1), [97, 32], 20)
call check(d_all(3), [98, 99], 21)
call check(d_part(2), [113, 32], 22)
call check(d_scalar, [101, 32], 23)
d_part(1) = ck_'l'
d_part(3) = ck_'o'
call check(d_part(2), [113, 32], 24)
call check(p_init(1), [97, 98], 25)
call check(p_init(2), [99, 100], 26)
p_none = [ck_'12', ck_'34']
call check(p_none(2), [51, 52], 27)
call check(p_data(1), [109, 32], 28)
call check(p_data(2), [110, 111], 29)
call check(p_short(2), [99, 100, 32, 32], 30)
call check(p_long(2), [100, 101], 31)
call check(p_wide(1), [233, 32, 32], 32)
call check(p_wide(2), [8364, 32, 32], 33)
call check(p_s, [233, 32, 32], 34)
call check(p_same(2), [8364, 32, 32], 44)
call check(p_large(300), [945, 946, 32], 45)
copy = p_short
copy(1) = m_wide(1)
call check(copy(1), [233, 8364, 32, 32], 35)
call check(copy(2), [99, 100, 32, 32], 36)
whole = m_2d
m_2d = ck_'+'
call check(whole(2, 2), [103, 104], 37)
call check(m_2d(2, 2), [43, 32], 38)
call check(m_same_long(1), [945, 946], 40)
call check(m_same_long(2), [945, 946], 41)
call check(m_large(1), [8364, 120, 32], 42)
call check(m_large(300), [8364, 120, 32], 43)
m_none = m_init(1)
call check(m_none(3), [97, 98], 39)
if (one(2) /= 'de' .or. ichar(one(3)(3:3)) /= 32 .or. one_same(2) /= 'x') then
    error stop
end if
do k = 1, 2
    call saved(k)
end do
end program
