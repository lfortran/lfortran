module associate_character_component_01_mod
implicit none

type :: item
    integer :: before = 1
    character(6) :: c = "abcdef"
    integer :: after = 2
end type

type, extends(item) :: child
    integer :: n = 3
end type

type :: box
    type(item) :: a(3)
end type

contains

subroutine fill(a)
type(item), intent(inout) :: a(:)
integer :: i
do i = 1, size(a)
    write(a(i)%c, "(i6.6)") i * 111111 + 12345
end do
end subroutine

subroutine check(a, expected)
type(item), intent(in) :: a(:)
character(*), intent(in) :: expected(:)
integer :: i
if (size(a) /= size(expected)) error stop "size"
do i = 1, size(a)
    if (a(i)%c /= expected(i)) error stop "value"
    if (a(i)%before /= 1 .or. a(i)%after /= 2) error stop "neighbour"
end do
end subroutine

subroutine compare(q, expected)
character(*), intent(in) :: q(:), expected(:)
if (len(q) /= 6) error stop "length of the dummy argument"
if (size(q) /= size(expected)) error stop "size of the dummy argument"
if (any(q /= expected)) error stop "value of the dummy argument"
end subroutine

subroutine change(q)
character(*), intent(inout) :: q(:)
q(size(q)) = "last"
end subroutine

subroutine change_explicit(n, q)
integer, intent(in) :: n
character(6), intent(inout) :: q(n)
q(n) = "expl"
end subroutine

elemental subroutine quote(q)
character(*), intent(inout) :: q
q = "<" // q(2:5) // ">"
end subroutine

subroutine leave_early(a, k)
type(item), intent(inout) :: a(:)
integer, intent(in) :: k
integer :: i
do i = 1, 3
    associate (q => a%c)
        q(i) = "early"
        if (i == k) return
        if (i == 1) cycle
        q(i)(6:6) = "!"
        if (k == 0) exit
    end associate
end do
end subroutine

subroutine dummies(d, r, p)
type(item), intent(inout) :: d(:)
type(item), intent(in) :: r(0:)
type(item), intent(inout) :: p(:)
associate (q => d%c, s => r%c, t => p%c)
    if (lbound(s, 1) /= 1 .or. ubound(s, 1) /= 3) error stop "bounds"
    q(1:2) = s(2:3)
    t(2) = s(1)
end associate
end subroutine

end module

program associate_character_component_01
! An associate name for a character component of an array of derived type
use associate_character_component_01_mod
implicit none
type(item), target :: a(3), b(5), m(2, 3)
type(item), allocatable :: h(:)
type(item), pointer :: p(:)
type(child) :: e(3)
type(box) :: w(2)
character(6) :: s(3)
integer :: i, v(2)

! References
call fill(a)
associate (q => a%c)
    if (len(q) /= 6 .or. size(q) /= 3 .or. lbound(q, 1) /= 1) error stop 1
    if (any(q /= ["123456", "234567", "345678"])) error stop 2
    if (q(2) /= "234567" .or. q(3)(2:3) /= "45") error stop 3
    if (any(q(:)(2:3) /= ["23", "34", "45"])) error stop 4
    if (any(q(3:1:-2) /= ["345678", "123456"])) error stop 5
    v = [3, 1]
    if (any(q(v) /= ["345678", "123456"])) error stop 6
    s = q
    if (s(2) // q(3) /= "234567345678") error stop 7
    call compare(q, s)
    call compare(q(2:3), s(2:3))
end associate
call check(a, ["123456", "234567", "345678"])

! Definitions, also of the selector itself
associate (q => a%c)
    q(1) = "one"
    a(2)%c = "two"
    if (q(2) /= "two") error stop 8
    q(:)(6:6) = "."
    call check(a, ["one  .", "two  .", "34567."])
    q(2:3) = q(1:2)
    call check(a, ["one  .", "one  .", "two  ."])
    q = q(3:1:-1)
    call check(a, ["two  .", "one  .", "one  ."])
    q = "same"
    call check(a, ["same", "same", "same"])
    q = ["x1", "x2", "x3"]
end associate
call check(a, ["x1", "x2", "x3"])

! Actual arguments
call fill(a)
associate (q => a%c)
    call change(q)
    call change(q(1:2))
    call check(a, ["123456", "last  ", "last  "])
    call change_explicit(1, q)
    call quote(q)
end associate
call check(a, ["<xpl >", "<ast >", "<ast >"])

! Sections, whose subscripts are evaluated once
call fill(b)
i = 2
associate (q => b(i:i + 1)%c, r => b(5:1:-2)%c)
    i = 4
    q(2) = "q2"
    if (any(r /= ["567900", "q2    ", "123456"])) error stop 9
    r(1) = "r1"
end associate
call check(b, ["123456", "234567", "q2    ", "456789", "r1    "])

! Allocatable and pointer arrays, rank 2
allocate(h(-1:1))
call fill(h)
associate (q => h%c)
    if (lbound(q, 1) /= 1 .or. q(1) /= "123456") error stop 10
    q(3) = "h3"
end associate
call check(h, ["123456", "234567", "h3    "])
call fill(b)
p => b(1:5:2)
associate (q => p%c)
    p => a
    q(2) = "p2"
end associate
call check(b, ["123456", "234567", "p2    ", "456789", "567900"])
associate (q => m%c)
    if (any(shape(q) /= [2, 3])) error stop 11
    q(2, :) = "row"
    q(1, 3) = "elem"
end associate
if (any(m(2, :)%c /= "row") .or. m(1, 3)%c /= "elem" .or. m(1, 1)%c /= "abcdef") error stop 12

! Inherited components, and components of components
call fill(e%item)
associate (q => e%c)
    if (any(q /= ["123456", "234567", "345678"])) error stop 13
    q(2) = "e2"
end associate
call check(e%item, ["123456", "e2    ", "345678"])
if (any(e%n /= 3)) error stop 14
call fill(w(1)%a)
i = 1
associate (q => w(i)%a%c)
    i = 2
    q(3) = "w3"
end associate
call check(w(1)%a, ["123456", "234567", "w3    "])
call check(w(2)%a, ["abcdef", "abcdef", "abcdef"])

! Nested constructs
call fill(a)
associate (q => a%c)
    associate (r => q, z => q(1))
        if (any(r /= ["123456", "234567", "345678"])) error stop 15
        r(2) = "r1"
        z(1:1) = "z"
    end associate
    block
        character(len(q)) :: t(size(q))
        t = q
        if (any(t /= ["z23456", "r1    ", "345678"])) error stop 16
        q(3) = t(1)
    end block
end associate
call check(a, ["z23456", "r1    ", "z23456"])

! Branches out of the construct
call fill(a)
call leave_early(a, 2)
call check(a, ["early ", "early ", "345678"])
call fill(a)
call leave_early(a, 0)
call check(a, ["early ", "early!", "345678"])

call fill(a)
call fill(b)
call dummies(b(1:3), a, e%item)
call check(b, ["234567", "345678", "345678", "456789", "567900"])
call check(e%item, ["123456", "123456", "345678"])
end program
