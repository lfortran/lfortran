! Substrings in EQUIVALENCE: of scalars and array elements, with other
! characters and other types, in a module, a procedure and a common block,
! and the initial values of the variables.
module equivalence_substring_01_mod
implicit none
integer :: i
character(12) :: text
character(3) :: middle, codes(2)
character(4) :: head
integer(4) :: number
character(8) :: mixed
equivalence (text(5:7), middle), (codes(2), text(10:12))
equivalence (mixed(5:8), number), (mixed(1:), head)
data text /'abcdefghijkl'/
end module

subroutine locals(call_number)
implicit none
integer, intent(in) :: call_number
character(10) :: line, wide
character(1) :: ch(10)
character(4) :: words(3), part, left, right
character(6) :: six
character(5) :: saved, tail
character(2) :: first
integer, parameter :: n = 3
integer(4) :: kount
character(8) :: bytes
character(4) :: x(3), y(3)
equivalence (ch(1), line(1:1))
equivalence (words(2)(3:4), part(1:2)), (wide(n:n + 1), words(1)(1:2))
! no variable contains the others
equivalence (left(3:4), right(1:2)), (right(3:), six(:2)), (x(3), y(1))
equivalence (saved(2:5), tail(1:4)), (saved(:2), first)
equivalence (bytes(5:8), kount)
save saved
data saved /'12345'/

line = 'abcdefghij'
if (ch(1) /= 'a' .or. ch(10) /= 'j') error stop
ch(4) = 'X'
if (line /= 'abcXefghij') error stop

words = ['abcd', 'efgh', 'ijkl']
if (part /= 'ghij') error stop
if (wide(3:10) /= 'abcdefgh') error stop
part = 'WXYZ'
if (words(1) /= 'abcd' .or. words(2) /= 'efWX' .or. words(3) /= 'YZkl') error stop
if (wide(7:10) /= 'efWX') error stop

six = '......'
left = 'abcd'
right(3:4) = 'ef'
if (right /= 'cdef' .or. six /= 'ef....') error stop
six(1:1) = 'E'
if (right /= 'cdEf' .or. left /= 'abcd') error stop

x = 'aaaa'
y = 'bbbb'
if (x(2) /= 'aaaa' .or. x(3) /= 'bbbb' .or. y(3) /= 'bbbb') error stop

if (call_number == 1) then
    if (saved /= '12345' .or. first /= '12' .or. tail(1:4) /= '2345') error stop
    tail(4:4) = 'z'
else
    if (saved /= '1234z') error stop
end if

bytes = 'abcdefgh'
kount = transfer('WXYZ', kount)
if (bytes /= 'abcdWXYZ') error stop
end subroutine

! DATA gives the values of an array of any rank in element order
subroutine data_lists(call_number)
implicit none
integer, intent(in) :: call_number
integer :: i, j
character(2) :: grid(2, 3), cube(2, 1, 2), last(4)
character(12) :: row
character(4) :: words(0:1, -1:0), hyper(1, 2, 1, 2), codes(2, 2)
character(1) :: single
integer(4) :: numbers(4), plane(2, 2)
real(8) :: x(2, 2), y(4)
equivalence (grid, row), (cube(2, 1, 1), last(1)), (words, numbers)
equivalence (hyper(1, 2, 1, 1)(2:3), single), (codes(1, 1), plane(2, 1)), (x, y)
data grid /'ab', 'cd', 'ef', 'gh', 'ij', 'kl'/, cube /2*'mn', 'op', 'qr'/
data words /'abcd', 'efgh', 'ijkl', 'mnop'/, hyper /'ABCD', 'EFGH', 'IJKL', 'MNOP'/
data ((codes(i, j), i = 1, 2), j = 1, 2) /'qrst', 'uvwx', 'yzab', 'cdef'/
data x /1, 2.5d0, 2*4/

if (row /= 'abcdefghijkl' .or. grid(2, 1) /= 'cd' .or. grid(1, 3) /= 'ij') error stop
if (cube(1, 1, 1) /= 'mn' .or. any(last(:3) /= ['mn', 'op', 'qr'])) error stop
if (words(1, -1) /= 'efgh' .or. words(0, 0) /= 'ijkl') error stop
if (numbers(4) /= transfer('mnop', numbers(4))) error stop
if (hyper(1, 1, 1, 2) /= 'IJKL') error stop
if (codes(2, 1) /= 'uvwx' .or. codes(1, 2) /= 'yzab') error stop
if (plane(1, 2) /= transfer('uvwx', plane(1, 2))) error stop
if (any(y /= [1d0, 2.5d0, 4d0, 4d0])) error stop
! The DATA statements initialize the variables only once.
if (call_number == 1) then
    if (single /= 'F') error stop
    single = 'f'
else
    if (hyper(1, 2, 1, 1) /= 'EfGH') error stop
end if
end subroutine

! The size of this kind depends on the processor.
subroutine extended()
implicit none
integer, parameter :: ep = selected_real_kind(18)
character(32) :: s, t
real(ep) :: x, y
equivalence (s(17:32), x), (y, t(1:))
s = repeat('a', 32)
x = 1.5_ep
y = 2.5_ep
if (s(:16) /= repeat('a', 16) .or. s(17:) == repeat('a', 16)) error stop
s(:16) = s(17:)
x = 3.5_ep
if (s(17:) == s(:16)) error stop
s(17:) = s(:16)
if (x /= 1.5_ep .or. y /= 2.5_ep) error stop
end subroutine

subroutine in_common()
implicit none
character(6) :: name, pair(2), inner
character(3) :: tag
character(2) :: last
common /names/ name, pair
equivalence (name(3:5), tag), (pair(2)(5:6), last), (inner(2:2), tag(3:3))
name = 'abcdef'
pair = ['ghijkl', 'mnopqr']
if (tag /= 'cde' .or. last /= 'qr' .or. inner /= 'defghi') error stop
tag = 'CDE'
last = 'QR'
inner(4:4) = 'G'
end subroutine

program equivalence_substring_01
use equivalence_substring_01_mod
implicit none
character(6) :: name, pair(2)
common /names/ name, pair
character(5) :: s
character(2) :: t
equivalence (s(2:3), t)
data s /'vwxyz'/

if (text /= 'abcdefghijkl' .or. middle /= 'efg') error stop
if (codes(1) /= 'ghi' .or. codes(2) /= 'jkl') error stop
middle = 'EFG'
codes(2)(2:2) = 'K'
if (text /= 'abcdEFGhijKl' .or. codes(1) /= 'Ghi') error stop
mixed = 'abcdefgh'
if (number /= transfer('efgh', number) .or. head /= 'abcd') error stop
number = transfer('WXYZ', number)
if (mixed /= 'abcdWXYZ') error stop

do i = 1, 2
    call locals(i)
    call data_lists(i)
end do
call extended()

call in_common()
if (name /= 'abCDEf' .or. pair(1) /= 'Ghijkl' .or. pair(2) /= 'mnopQR') error stop

if (t /= 'wx') error stop
t = 'WX'
if (s /= 'vWXyz') error stop
end program
