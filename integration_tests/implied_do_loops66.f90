program implied_do_loops66
! Implied-do array constructors of substrings of a deferred-length string:
! the length of the elements uses the implied-do variable, so it must not be
! evaluated before the loop sets that variable (#20924, #20925, #17396)
implicit none
character(len=:), allocatable :: s, raw_line, w
character(len=:), allocatable :: r(:)
character(len=1), allocatable :: a(:)
character(len=2), allocatable :: b(:)
character(len=4) :: t(2)
logical :: m(5)
integer :: i, j, n, first, last

s = 'a,b,c,d'
n = len(s)
a = [(s(i:i), i=1,n)]
if (size(a) /= 7) error stop 1
if (a(1) /= 'a' .or. a(2) /= ',' .or. a(7) /= 'd') error stop 2
if (count(a == ',') /= 3) error stop 3

b = [(s(i:i+1), i=1,n-1,2)]
if (size(b) /= 3) error stop 4
if (b(1) /= 'a,' .or. b(2) /= 'b,' .or. b(3) /= 'c,') error stop 5

b = [((s(j:j+1), j=i,i+1), i=1,3,2)]
if (size(b) /= 4) error stop 6
if (b(1) /= 'a,' .or. b(2) /= ',b' .or. b(3) /= 'b,' .or. b(4) /= ',c') error stop 7

a = [(s(i:i), i=1,0)]
if (size(a) /= 0) error stop 8

raw_line = '  "intercept": [-1.00000000,0.00000000,1.00000000],'
first = index(raw_line, '[')
last = first + index(raw_line(first+1:), ']')
associate(commas => count("," == [(raw_line(i:i), i=first+1,last-1)]))
    n = commas + 1
end associate
if (n /= 3) error stop 9

! #17396: the length indexes an array with the implied-do variable
t = ['ab  ', 'cd  ']
if (len([(t(i)(1:len_trim(t(i))), i = 1, 2)]) /= 2) error stop 10
b = [(t(i)(1:len_trim(t(i))), i = 1, 2)]
if (b(1) /= 'ab' .or. b(2) /= 'cd') error stop 11

w = 'abcde'
r = [(w(1:i+1), i = 1, 1)]
if (len(r) /= 2 .or. size(r) /= 1) error stop 12
if (r(1) /= 'ab') error stop 13
if (len([([w(1:i+1), 'yo'], i = 1, 1)]) /= 2) error stop 14
r = [([w(1:i+1), 'yo'], i = 1, 1)]
if (size(r) /= 2 .or. r(1) /= 'ab' .or. r(2) /= 'yo') error stop 15

s = 'a,b,c'
m = ',' == [(s(i:i), i=1,5)]
if (.not. m(2) .or. .not. m(4) .or. m(1) .or. m(3) .or. m(5)) error stop 16

print *, a, b, n, r
end program
