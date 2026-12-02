program pdt_28
! CHARACTER components whose kind is a kind type parameter of a
! parameterized derived type.
implicit none
type :: t(k)
    integer, kind :: k = 1
    character(kind=k) :: c
    character(len=5, kind=k) :: s
    character(kind=k, len=3) :: u(2)
end type
type(t(1)) :: x
type(t) :: y
type(t(4)) :: w

x%c = 'a'
x%s = 'hello'
x%u = ['abc', 'def']
y%c = 'b'
y%s = 'world'
y%u(2) = 'xyz'
if (x%c /= 'a') error stop 1
if (x%s /= 'hello') error stop 2
if (len(x%s) /= 5) error stop 3
if (len(x%c) /= 1) error stop 4
if (kind(x%s) /= 1) error stop 5
if (kind(y%c) /= 1) error stop 6
if (y%s // y%c /= 'worldb') error stop 7
if (x%u(1) // x%u(2) /= 'abcdef') error stop 8
if (len(y%u) /= 3 .or. size(y%u) /= 2) error stop 9
if (y%u(2) /= 'xyz') error stop 10
w%s = 4_'quart'
w%c = 4_'q'
if (kind(w%s) /= 4 .or. kind(w%c) /= 4) error stop 11
if (len(w%s) /= 5) error stop 12
if (w%c // w%s /= 4_'qquart') error stop 13
print *, x%c, x%s, y%c, y%s, x%u
end program
