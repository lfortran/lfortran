module string_null_char_01_mod
implicit none
character(len=*), parameter :: nul = achar(0)
character(len=*), parameter :: a = "x"//nul//"y", b = "x"//nul//"k"
character(len=3), parameter :: v(3) = [character(len=3) :: "x", a, b]
end module

program string_null_char_01
! Null characters in constant expressions are characters like all others
use string_null_char_01_mod
implicit none
logical, parameter :: eq = a == "x", ne = a /= b, gt = a > b, ge = b >= a, lt = b < a, le = a <= b
logical, parameter :: pad(4) = ["x"//nul == "x ", "x"//nul < "x ", "x  " == "x", "x" > "x"//achar(9)]
logical, parameter :: elemental_eq(3) = v == "x"
logical, parameter :: lex(4) = [llt("x"//nul, "x "), lgt(a, b), lge(b, a), lle(a, b)]
character(len=3), parameter :: m1 = merge("t"//nul//"u", "fff", .true.)
character(len=3), parameter :: m2 = merge("t"//nul//"u", "fff", .false.)
character(len=3), parameter :: hi = max(a, b), lo = min("x  ", b), hi2 = max("x", a)
integer, parameter :: loc(5) = [minloc(v, 1), maxloc(v, 1), findloc(v, b, 1), findloc(v, "x", 1), findloc(v, "z", 1)]
character(len=3), parameter :: s(2) = spread(a, 1, 2)
character(len=3), parameter :: c(3) = cshift(v, 1), e(3) = eoshift(v, 1, a), e2(3) = eoshift(v, 1)
! A shorter value is padded, and the mask still counts
logical, parameter :: only2(3) = [.false., .true., .false.]
integer, parameter :: masked(3) = [findloc(v, "x", 1, only2), findloc(v, "x", 1, .not. only2), findloc(v, b, 1, only2)]
integer, parameter :: ascii(2) = [selected_char_kind("ASCII"//nul), selected_char_kind("ASCII")]
integer, parameter :: ck = selected_char_kind("ISO_10646")
character(kind=ck, len=1), parameter :: u = merge(char(233, ck), ck_"e", .true.)
integer, parameter :: us = len(spread(char(233, ck), 1, 2))
! Characters of kind 4 have the order of their code points: null, a, e with acute, euro sign
character(kind=ck, len=1), parameter :: nul4 = char(0, ck), eur = char(8364, ck)
character(kind=ck, len=3), parameter :: v4(4) = [character(kind=ck, len=3) :: ck_"a", ck_"a"//nul4, ck_"a"//eur, u]
logical, parameter :: lt4(4) = [ck_"a"//nul4 < ck_"a", u < eur, eur > ck_"abc", u == u//ck_"  "]
integer, parameter :: loc4(4) = [minloc(v4, 1), maxloc(v4, 1), findloc(v4, ck_"a", 1), findloc(v4, u, 1)]
character(kind=ck, len=3), parameter :: hi4 = max(u, ck_"abc"), lo4 = min(eur//eur, u, ck_"zzz"), nu4 = min(ck_"abc", nul4)
character(len=3) :: d(2), r
integer :: bounds(merge(3, 5, a == "x")), k
data d /a, b/

if (eq .or. .not. ne .or. .not. gt .or. ge .or. .not. lt .or. le) error stop 1
if (pad(1) .or. .not. pad(2) .or. .not. pad(3) .or. .not. pad(4)) error stop 2
if (any(elemental_eq .neqv. [.true., .false., .false.])) error stop 3
if (any(lex .neqv. [.true., .true., .false., .false.])) error stop 4
call check(m1, "t"//nul//"u", 5)
call check(m2, "fff", 6)
call check(hi, "x"//nul//"y", 7)
call check(lo, "x"//nul//"k", 8)
call check(hi2, "x  ", 9)
if (any(loc /= [3, 1, 3, 1, 0])) error stop 10
do k = 1, 2
    call check(s(k), "x"//nul//"y", 11)
end do
call check(c(1), "x"//nul//"y", 12)
call check(c(2), "x"//nul//"k", 13)
call check(c(3), "x  ", 14)
call check(e(2), "x"//nul//"k", 15)
call check(e(3), "x"//nul//"y", 16)
call check(e2(1), "x"//nul//"y", 17)
call check(e2(3), "   ", 18)
if (ascii(1) /= -1 .or. ascii(2) /= 1) error stop 19
if (ichar(u) /= 233 .or. us /= 1) error stop 20
call check(d(1), "x"//nul//"y", 21)
call check(d(2), "x"//nul//"k", 22)
if (size(bounds) /= 5) error stop 23
if (any(masked /= [0, 1, 0])) error stop 35
if (.not. all(lt4)) error stop 27
if (any(loc4 /= [2, 4, 1, 4])) error stop 28
call check4(hi4, [233, 32, 32], 29)
call check4(lo4, [122, 122, 122], 30)
call check4(nu4, [0, 32, 32], 31)
call check4(max(u, ck_"ab"), [233, 32], 32)
call check4(min(eur//eur, eur//ck_"abc"), [8364, 97, 98, 99], 33)
call check4(max(u//u, ck_"abc"), [233, 233, 32], 34)
! The same comparisons at run time
r = a
if (r == "x" .or. r /= a .or. r < b .or. llt(r, b)) error stop 24
if (a == "x") error stop 25
if ("x"//nul >= "x ") error stop 26

contains

subroutine check(value, expected, code)
! Compares the characters one by one
character(len=*), intent(in) :: value, expected
integer, intent(in) :: code
integer :: i
if (len(value) /= len(expected)) error stop code
do i = 1, len(value)
    if (iachar(value(i:i)) /= iachar(expected(i:i))) error stop code
end do
end subroutine

subroutine check4(value, expected, code)
character(kind=ck, len=*), intent(in) :: value
integer, intent(in) :: expected(:), code
integer :: i
if (len(value) /= size(expected)) error stop code
do i = 1, len(value)
    if (ichar(value(i:i)) /= expected(i)) error stop code
end do
end subroutine

end program
